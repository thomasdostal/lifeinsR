# mortality_table.R
# Parser, active-table state management, and actuarial lookup utilities
# for Statistik Austria period life tables (Sterbetafeln: .ods, .xlsx, .xls)

# Internal package/script state for the currently active mortality table
.mort_env <- new.env(parent = emptyenv())

# 1-based column indices (A = 1 ... S = 19)
# Column A (1) = Age x; Column T (20) = Duplicate Age x (excluded by A7:S108 range)
.SEX_COLUMNS <- list(
  male = c(
    qx = 2L,  # B: Mortality probability
    lx = 3L,  # C: Survivors at age x (labeled I_x in sheet)
    dx = 4L,  # D: Deaths in interval [x, x+1)
    Lx = 5L,  # E: Stationary population in interval
    Tx = 6L,  # F: Total stationary population above age x
    ex = 7L   # G: Remaining life expectancy at age x
  ),
  female = c(
    qx = 8L,  # H
    lx = 9L,  # I
    dx = 10L, # J
    Lx = 11L, # K
    Tx = 12L, # L
    ex = 13L  # M
  ),
  unisex = c(
    qx = 14L, # N
    lx = 15L, # O
    dx = 16L, # P
    Lx = 17L, # Q
    Tx = 18L, # R
    ex = 19L  # S
  )
)

# Internal helper to check reader package availability based on file extension
.get_file_reader <- function(file) {
  ext <- tolower(tools::file_ext(file))
  if (ext == "ods") {
    if (!requireNamespace("readODS", quietly = TRUE)) {
      stop(
        "Package 'readODS' is required to read .ods files. Install it via: install.packages(\"readODS\")",
        call. = FALSE
      )
    }
    return("ods")
  }
  if (ext %in% c("xlsx", "xls")) {
    if (!requireNamespace("readxl", quietly = TRUE)) {
      stop(
        "Package 'readxl' is required to read Excel files. Install it via: install.packages(\"readxl\")",
        call. = FALSE
      )
    }
    return("excel")
  }
  stop(
    sprintf("Unsupported file extension '.%s'. Expected .ods, .xlsx, or .xls.", ext),
    call. = FALSE
  )
}

# Internal helper to list all sheets in an .ods or Excel workbook
.get_all_sheets <- function(file) {
  reader <- .get_file_reader(file)
  if (reader == "ods") {
    readODS::list_ods_sheets(file)
  } else {
    readxl::excel_sheets(file)
  }
}

# Internal helper to list yearly sheets (4-digit year names) in a workbook
.list_year_sheets <- function(file) {
  sheets <- .get_all_sheets(file)
  year_sheets <- sheets[grepl("^\\d{4}$", sheets)]
  if (length(year_sheets) > 0L) year_sheets else sheets
}

# Internal helper for interactive console menu selection
.choose_option <- function(options, title) {
  if (length(options) == 0L) {
    stop("No options available for selection.", call. = FALSE)
  }
  if (length(options) == 1L) {
    return(options[[1L]])
  }
  if (!interactive()) {
    stop(
      sprintf("Interactive selection required ('%s'), but session is non-interactive.", title),
      call. = FALSE
    )
  }

  choice <- utils::menu(options, title = title)
  if (choice == 0L) {
    stop("Selection cancelled.", call. = FALSE)
  }
  options[[choice]]
}

#' Load a Single Mortality Table from a Statistik Austria Workbook (.ods / .xlsx)
#'
#' Parses a specific yearly sheet and sex block using the fixed Statistik Austria
#' layout (range `A7:S108`, ages 0 through 101+).
#'
#' @param file Path to the `.ods`, `.xlsx`, or `.xls` file.
#' @param sheet Sheet name / year (e.g., `"2025"` or `2025`).
#' @param sex One of `"unisex"`, `"female"`, or `"male"`.
#' @return A `data.frame` with columns `x`, `qx`, `lx`, `dx`, `Lx`, `Tx`, and `ex`.
#' @export
load_mort_table <- function(file, sheet, sex = c("unisex", "female", "male")) {
  if (is.null(file) || !file.exists(file)) {
    stop("Mortality table file not found: ", as.character(file), call. = FALSE)
  }

  reader <- .get_file_reader(file)
  sex <- match.arg(sex)
  sheet <- as.character(sheet)

  available_sheets <- .get_all_sheets(file)
  if (!sheet %in% available_sheets) {
    stop(
      sprintf("Sheet '%s' not found in '%s'.", sheet, basename(file)),
      call. = FALSE
    )
  }

  # Range A7:S108 contains ages 0 through "101 und älter" (102 rows x 19 cols),
  # bypassing merged headers in rows 1-6, duplicate age in col T, and row 110 footnotes.
  if (reader == "ods") {
    raw <- readODS::read_ods(
      path = file,
      sheet = sheet,
      range = "A7:S108",
      col_names = FALSE,
      col_types = NA
    )
  } else {
    raw <- readxl::read_excel(
      path = file,
      sheet = sheet,
      range = "A7:S108",
      col_names = FALSE,
      col_types = "text",
      .name_repair = "minimal"
    )
  }

  # Strip zero-width spaces (\u200b) and whitespace, map "101 und älter" -> 101
  age_clean <- trimws(gsub("\u200b", "", as.character(raw[[1L]]), fixed = TRUE))
  age_num <- as.integer(sub("^101.*$", "101", age_clean))

  cols <- .SEX_COLUMNS[[sex]]
  out <- data.frame(x = age_num, stringsAsFactors = FALSE)

  for (metric in names(cols)) {
    col_idx <- cols[[metric]]
    vals <- trimws(gsub("\u200b", "", as.character(raw[[col_idx]]), fixed = TRUE))
    vals[vals == ""] <- NA_character_
    vals <- gsub(",", ".", vals, fixed = TRUE)
    out[[metric]] <- suppressWarnings(as.numeric(vals))
  }

  out
}

#' Select and Activate a Mortality Table
#'
#' Loads a mortality table into the active session state (`.mort_env`). Any
#' omitted argument (`file`, `sheet`, or `sex`) prompts an interactive menu.
#'
#' @param file Optional path to the `.ods`, `.xlsx`, or `.xls` workbook.
#' @param sheet Optional sheet name (year).
#' @param sex Optional `"unisex"`, `"female"`, or `"male"`.
#' @return The loaded mortality table `data.frame` (invisibly).
#' @export
select_mort_table <- function(file = NULL, sheet = NULL, sex = NULL) {
  if (is.null(file)) {
    table_files <- list.files(pattern = "\\.(ods|xlsx?)$", ignore.case = TRUE)
    if (length(table_files) > 0L && interactive()) {
      picked <- .choose_option(c(table_files, "Browse..."), "Select mortality table file:")
      file <- if (picked == "Browse...") file.choose() else picked
    } else if (interactive()) {
      file <- file.choose()
    } else {
      stop("Argument 'file' must be provided in non-interactive mode.", call. = FALSE)
    }
  }

  if (!file.exists(file)) {
    stop("File does not exist: ", file, call. = FALSE)
  }

  sheets <- .list_year_sheets(file)

  if (is.null(sheet)) {
    sheet <- .choose_option(sheets, "Select year (sheet):")
  } else {
    sheet <- as.character(sheet)
  }

  if (is.null(sex)) {
    sex <- .choose_option(c("unisex", "female", "male"), "Select sex:")
  } else {
    sex <- match.arg(sex, c("unisex", "female", "male"))
  }

  tbl <- load_mort_table(file = file, sheet = sheet, sex = sex)

  .mort_env$file   <- normalizePath(file, mustWork = TRUE)
  .mort_env$sheets <- sheets
  .mort_env$sheet  <- sheet
  .mort_env$sex    <- sex
  .mort_env$table  <- tbl

  message(sprintf(
    "Loaded '%s' (sheet '%s', %s)",
    basename(.mort_env$file),
    .mort_env$sheet,
    .mort_env$sex
  ))
  invisible(tbl)
}

#' Get the Currently Active Mortality Table
#'
#' @return The active mortality table `data.frame`.
#' @export
get_mort_table <- function() {
  if (is.null(.mort_env$table)) {
    stop("No mortality table loaded. Call select_mort_table() first.", call. = FALSE)
  }
  .mort_env$table
}

#' Switch Sex of the Active Mortality Table
#'
#' @param sex Optional `"unisex"`, `"female"`, or `"male"`. Opens menu if `NULL`.
#' @return The updated mortality table `data.frame` (invisibly).
#' @export
switch_mort_table_sex <- function(sex = NULL) {
  if (is.null(.mort_env$file)) return(select_mort_table(sex = sex))
  if (is.null(sex)) {
    sex <- .choose_option(c("unisex", "female", "male"), "Select sex:")
  } else {
    sex <- match.arg(sex, c("unisex", "female", "male"))
  }

  .mort_env$sex   <- sex
  .mort_env$table <- load_mort_table(.mort_env$file, .mort_env$sheet, sex)
  message(sprintf("Switched to '%s' (sheet '%s')", sex, .mort_env$sheet))
  invisible(.mort_env$table)
}

#' Switch Sheet (Year) of the Active Mortality Table
#'
#' @param sheet Optional sheet name. Opens menu if `NULL`.
#' @return The updated mortality table `data.frame` (invisibly).
#' @export
switch_mort_table_sheet <- function(sheet = NULL) {
  if (is.null(.mort_env$file)) return(select_mort_table(sheet = sheet))
  if (is.null(sheet)) sheet <- .choose_option(.mort_env$sheets, "Select year (sheet):")

  .mort_env$sheet <- as.character(sheet)
  .mort_env$table <- load_mort_table(.mort_env$file, sheet, .mort_env$sex)
  message(sprintf("Switched to sheet '%s' (%s)", sheet, .mort_env$sex))
  invisible(.mort_env$table)
}

#' Switch File, Sheet, and Sex
#'
#' @return The newly selected mortality table `data.frame` (invisibly).
#' @export
switch_mort_table_general <- function() {
  select_mort_table()
}

#' t-Year Survival Probability (t_p_x)
#'
#' @param x Integer age.
#' @param t Duration in years.
#' @param table Optional mortality table `data.frame` (defaults to active table).
#' @return Numeric survival probability \eqn{_t p_x}.
#' @export
tpx <- function(x, t, table = get_mort_table()) {
  if (any(x < 0 | t < 0, na.rm = TRUE)) {
    stop("Age 'x' and duration 't' must be non-negative.", call. = FALSE)
  }
  max_age <- max(table$x)
  ifelse(
    t == 0,
    1,
    ifelse(
      x >= max_age | (x + t) > max_age,
      0,
      table$lx[match(x + t, table$x)] / table$lx[match(x, table$x)]
    )
  )
}

#' t-Year Mortality Probability (t_q_x)
#'
#' @param x Integer age.
#' @param t Duration in years.
#' @param table Optional mortality table `data.frame` (defaults to active table).
#' @return Numeric mortality probability \eqn{_t q_x}.
#' @export
tqx <- function(x, t, table = get_mort_table()) {
  1 - tpx(x, t, table)
}
