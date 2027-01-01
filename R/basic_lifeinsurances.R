# life_insurance.R
# Actuarial calculations for life insurance contracts

insurance_types <- c("pure_endowment", "term", "endowment", "whole_life",
                     "annuity_certain", "term_annuity", "whole_life_annuity")

type_labels <- c(
  pure_endowment     = "Erlebensversicherung (n-j\u00e4hrig)",
  term               = "Ablebensversicherung (n-j\u00e4hrig)",
  endowment          = "Gemischte Versicherung (n-j\u00e4hrig)",
  whole_life         = "Ewige Ablebensversicherung",
  annuity_certain    = "Zeitrente",
  term_annuity       = "Tempor\u00e4re Leibrente",
  whole_life_annuity = "Lebenslange Leibrente"
)

is_annuity <- function(type) {
  type %in% c("annuity_certain", "term_annuity", "whole_life_annuity")
}

# Basic input checks
validate_basic <- function(type, x, n) {
  if (type %in% c("whole_life", "whole_life_annuity")) {
    if (!is.infinite(n)) stop("Use n = Inf for whole life contracts.")
  } else if (type != "annuity_certain") {
    if (is.infinite(n)) stop("This type requires a finite n.")
    if (n < 0 || n != round(n)) stop("n must be a non-negative integer.")
  }
  if (type != "annuity_certain") {
    if (is.null(x)) stop("This type requires an entry age x.")
    if (x < 0 || x != round(x)) stop("x must be a non-negative integer.")
  }
}

# Present value of an annuity-certain (no mortality)
annuity_certain_pv <- function(n, i, due = TRUE) {
  if (is.infinite(n)) {
    if (i <= 0) return(Inf)
    v <- 1 / (1 + i)
    return(if (due) 1 / (1 - v) else 1 / i)
  }
  if (n == 0) return(0)
  v <- 1 / (1 + i)
  k <- if (due) 0:(n - 1) else 1:n
  sum(v^k)
}

# Actuarial present value (sum insured = 1)
benefit_pv <- function(type, age, rem, i, due = TRUE, table = get_mort_table()) {
  if (type == "annuity_certain") return(annuity_certain_pv(rem, i, due))

  max_age <- max(table$x, na.rm = TRUE)
  if (age > max_age) return(NA_real_)
  v <- 1 / (1 + i)

  if (type == "pure_endowment") {
    if (rem == 0) return(1)
    if (age + rem > max_age) return(0)
    return(v^rem * tpx(age, rem, table = table))
  }

  if (type == "term") {
    if (rem == 0) return(0)
    total <- 0
    for (j in 0:min(rem - 1, max_age - age)) {
      total <- total + v^(j + 1) * tpx(age, j, table = table) *
        tqx(age + j, 1, table = table)
    }
    return(total)
  }

  if (type == "endowment") {
    return(benefit_pv("term", age, rem, i, due, table) +
             benefit_pv("pure_endowment", age, rem, i, due, table))
  }

  if (type == "whole_life") {
    total <- 0
    for (j in 0:(max_age - age)) {
      total <- total + v^(j + 1) * tpx(age, j, table = table) *
        tqx(age + j, 1, table = table)
    }
    return(total)
  }

  if (type == "term_annuity") {
    if (rem == 0) return(0)
    total <- 0
    if (due) {
      for (j in 0:min(rem - 1, max_age - age)) {
        total <- total + v^j * tpx(age, j, table = table)
      }
    } else {
      jmax <- min(rem, max_age - age)
      if (jmax < 1) return(0)
      for (j in 1:jmax) {
        total <- total + v^j * tpx(age, j, table = table)
      }
    }
    return(total)
  }

  if (type == "whole_life_annuity") {
    total <- 0
    if (due) {
      for (j in 0:(max_age - age)) {
        total <- total + v^j * tpx(age, j, table = table)
      }
    } else {
      if (age >= max_age) return(0)
      for (j in 1:(max_age - age)) {
        total <- total + v^j * tpx(age, j, table = table)
      }
    }
    return(total)
  }
}

# Net single premium / actuarial present value
#' Actuarial Present Value / Net Single Premium (Leistungsbarwert / Nettoeinmalprämie)
#'
#' Computes the actuarial present value (net single premium) of classical life
#' insurance contracts and annual annuities using a mortality table loaded via
#' [select_mort_table()] or [load_mort_table()].
#'
#' @details
#' Supported contract types (`type`):
#' - `"pure_endowment"`: n-year pure endowment (Erlebensversicherung), \eqn{_n E_x}.
#' - `"term"`: n-year term life insurance (Ablebensversicherung), benefit payable
#'   at the end of the year of death, \eqn{A^1_{x:\overline{n}|}}.
#' - `"endowment"`: n-year endowment insurance (gemischte Versicherung), benefit
#'   payable after `n` years or at the end of the year of death,
#'   \eqn{A_{x:\overline{n}|}}.
#' - `"whole_life"`: whole life insurance (ewige Ablebensversicherung), benefit
#'   payable at the end of the year of death, \eqn{A_x} (`n = Inf`).
#' - `"annuity_certain"`: annual annuity certain (Zeitrente), without mortality
#'   (`n` finite or `Inf` for a perpetuity).
#' - `"term_annuity"`: temporary life annuity (temporäre Leibrente), annual
#'   payouts for at most `n` years while alive.
#' - `"whole_life_annuity"`: whole life annuity (lebenslange Leibrente), annual
#'   payouts until death (`n = Inf`).
#'
#' @param type Character string specifying the contract type. One of
#'   `"pure_endowment"`, `"term"`, `"endowment"`, `"whole_life"`,
#'   `"annuity_certain"`, `"term_annuity"`, or `"whole_life_annuity"`.
#' @param x Non-negative integer entry age (ignored for `"annuity_certain"`).
#' @param n Contract duration in years (non-negative integer). Use `Inf` for
#'   `"whole_life"`, `"whole_life_annuity"`, or a perpetuity
#'   (`"annuity_certain"`).
#' @param i Annual effective interest rate (default `0.02`, must be greater than
#'   `-1`).
#' @param due Logical; if `TRUE` (default), annuity payments are made in advance
#'   (vorschüssig). If `FALSE`, payments are made in arrears (nachschüssig).
#'   Also controls premium timing in [net_premium()] and [net_premium_reserve()].
#' @param sum_insured Sum insured or annual annuity payout (default `1`,
#'   non-negative).
#' @param table Optional mortality table `data.frame` (defaults to the active
#'   table from [get_mort_table()]).
#' @return Numeric scalar giving the net single premium (Leistungsbarwert).
#' @seealso [net_premium()], [net_premium_reserve()], [plot_net_single_premium()],
#'   [select_mort_table()]
#' @examples
#' \dontrun{
#' select_mort_table()
#' net_single_premium("endowment", x = 30, n = 20, i = 0.02)
#' net_single_premium("whole_life", x = 40, i = 0.02)
#' net_single_premium("whole_life_annuity", x = 65, i = 0.02, due = TRUE)
#' net_single_premium("annuity_certain", n = 15, i = 0.02, due = FALSE)
#' }
#' @export
net_single_premium <- function(type, x = NULL, n = Inf, i = 0.02, due = TRUE,
                               sum_insured = 1, table = get_mort_table()) {
  type <- match.arg(type, insurance_types)
  validate_basic(type, x, n)
  if (i <= -1) stop("i must be greater than -1.")
  if (sum_insured < 0) stop("sum_insured must be non-negative.")

  sum_insured * benefit_pv(type, x, n, i, due, table)
}

# Net premium (annual or single)
#' Net Premium (Nettoprämie)
#'
#' Computes either the level annual net premium (laufende Jahresprämie) or the
#' single net premium (Einmalprämie) according to the equivalence principle.
#'
#' @details
#' When `premium_type = "auto"` (default), annual level net premiums are
#' returned for life insurance contracts (`"pure_endowment"`, `"term"`,
#' `"endowment"`, `"whole_life"`), and the single premium is returned for
#' annuities (`"annuity_certain"`, `"term_annuity"`, `"whole_life_annuity"`).
#'
#' @inheritParams net_single_premium
#' @param premium_type Character string; one of `"auto"` (default), `"annual"`,
#'   or `"single"`.
#' @return Numeric scalar giving the net premium.
#' @seealso [net_single_premium()], [net_premium_reserve()], [plot_net_premium()]
#' @examples
#' \dontrun{
#' select_mort_table()
#' net_premium("endowment", x = 30, n = 20, i = 0.02)
#' net_premium("term", x = 35, n = 15, i = 0.02, sum_insured = 100000)
#' net_premium("whole_life_annuity", x = 65, i = 0.02)
#' }
#' @export
net_premium <- function(type, x = NULL, n = Inf, i = 0.02, due = TRUE,
                        sum_insured = 1,
                        premium_type = c("auto", "annual", "single"),
                        table = get_mort_table()) {
  type <- match.arg(type, insurance_types)
  premium_type <- match.arg(premium_type)
  if (premium_type == "auto") {
    premium_type <- if (is_annuity(type)) "single" else "annual"
  }

  if (premium_type == "single") {
    return(net_single_premium(type, x, n, i, due, sum_insured, table))
  }

  validate_basic(type, x, n)

  apv <- benefit_pv(type, x, n, i, due, table)

  ann_type <- if (type == "whole_life") "whole_life_annuity" else
    if (type == "annuity_certain") "annuity_certain" else
      "term_annuity"
  denom <- benefit_pv(ann_type, x, n, i, due, table)

  if (is.na(apv) || is.na(denom) || denom <= 0) return(NA_real_)
  sum_insured * apv / denom
}

# Prospective net premium reserve at policy year k
#' Prospective Net Premium Reserve (Deckungskapital)
#'
#' Computes the prospective net premium reserve at the end of policy year `k`
#' for a classical life insurance contract or annuity.
#'
#' @details
#' For contracts with `due = TRUE` (vorschüssig), the reserve at policy year
#' `k` is evaluated immediately before any due premium or annuity payment at
#' time `k` (and for pure endowment/endowment contracts, immediately before the
#' maturity payout at `k = n`). For annuities with `due = FALSE` (nachschüssig),
#' it equals the present value of the remaining payments starting at `k + 1`
#' (immediately after the payment at time `k`).
#'
#' @inheritParams net_premium
#' @param k Optional non-negative integer policy year (or vector of years). If
#'   `NULL` (default), returns the full reserve path: `0:n` for finite
#'   durations, `0:(max_age - x)` for `"whole_life"` and `"whole_life_annuity"`,
#'   and `0:30` for a perpetuity (`"annuity_certain"` with `n = Inf`).
#' @return A numeric scalar if `length(k) == 1`, or a named numeric vector
#'   indexed by policy year `k`.
#' @seealso [net_single_premium()], [net_premium()], [plot_reserve()]
#' @examples
#' \dontrun{
#' select_mort_table()
#' net_premium_reserve("endowment", x = 30, n = 20, k = 10, i = 0.02)
#' net_premium_reserve("endowment", x = 30, n = 20, i = 0.02)
#' net_premium_reserve("whole_life", x = 40, i = 0.02)
#' }
#' @export
net_premium_reserve <- function(type, x = NULL, n = Inf, k = NULL, i = 0.02,
                                due = TRUE, sum_insured = 1,
                                premium_type = c("auto", "annual", "single"),
                                table = get_mort_table()) {
  type <- match.arg(type, insurance_types)
  premium_type <- match.arg(premium_type)
  if (premium_type == "auto") {
    premium_type <- if (is_annuity(type)) "single" else "annual"
  }

  if (is.null(k)) {
    if (is.finite(n)) {
      k_vec <- 0:n
    } else if (type == "annuity_certain") {
      k_vec <- 0:30
    } else {
      max_age <- max(table$x, na.rm = TRUE)
      k_vec <- 0:(max_age - x)
    }
  } else {
    if (any(k < 0) || any(k != round(k))) stop("k must be non-negative integers.")
    if (is.finite(n) && any(k > n)) stop("k cannot exceed n.")
    k_vec <- k
  }

  # annual premium per unit sum insured
  P_unit <- if (premium_type == "single" || (is.finite(n) && n == 0)) {
    0
  } else {
    suppressWarnings(net_premium(type, x, n, i, due, 1, "annual", table))
  }

  ann_type <- if (type == "whole_life") "whole_life_annuity" else
    if (type == "annuity_certain") "annuity_certain" else
      "term_annuity"

  res <- numeric(length(k_vec))
  for (idx in seq_along(k_vec)) {
    kj    <- k_vec[idx]
    age_k <- if (type == "annuity_certain") NULL else x + kj
    rem_k <- if (is.infinite(n)) Inf else n - kj

    pv_ben <- benefit_pv(type, age_k, rem_k, i, due, table)
    if (is.na(pv_ben)) { res[idx] <- NA_real_; next }

    if (premium_type == "single") {
      res[idx] <- sum_insured * pv_ben
      next
    }

    pv_prem <- benefit_pv(ann_type, age_k, rem_k, i, due, table)
    if (is.na(pv_prem)) {
      res[idx] <- NA_real_
    } else if (pv_prem == 0) {
      res[idx] <- sum_insured * pv_ben
    } else if (is.na(P_unit)) {
      res[idx] <- NA_real_
    } else {
      res[idx] <- sum_insured * (pv_ben - P_unit * pv_prem)
    }
  }

  if (length(res) > 1) names(res) <- as.character(k_vec)
  res
}

# Plot reserve over policy years
#' Plot the Net Premium Reserve Path (Deckungskapitalverlauf)
#'
#' Draws the prospective net premium reserve over policy years `k` using
#' base-R graphics.
#'
#' @inheritParams net_premium_reserve
#' @param col Line color (default `"#1f4e79"`).
#' @param lwd Line width (default `2`).
#' @param ... Additional graphical parameters passed to [graphics::plot()].
#' @return Invisibly returns the computed reserve vector from
#'   [net_premium_reserve()].
#' @seealso [net_premium_reserve()], [plot_net_single_premium()],
#'   [plot_net_premium()]
#' @examples
#' \dontrun{
#' select_mort_table()
#' plot_reserve("endowment", x = 30, n = 20, i = 0.02)
#' plot_reserve("term", x = 30, n = 20, i = 0.02)
#' plot_reserve("whole_life_annuity", x = 65, i = 0.02)
#' }
#' @export
plot_reserve <- function(type, x = NULL, n = Inf, k = NULL, i = 0.02,
                         due = TRUE, sum_insured = 1,
                         premium_type = c("auto", "annual", "single"),
                         table = get_mort_table(),
                         col = "#1f4e79", lwd = 2, ...) {
  type <- match.arg(type, insurance_types)
  res <- net_premium_reserve(type, x, n, k, i, due, sum_insured,
                             premium_type, table)

  k_vals <- if (!is.null(names(res))) as.numeric(names(res)) else
    if (!is.null(k)) as.numeric(k) else 0

  ok <- is.finite(res)
  if (!any(ok)) stop("No finite reserve values to plot.")

  graphics::plot(k_vals[ok], res[ok],
                 type = if (sum(ok) > 1) "l" else "p",
                 lwd = lwd, col = col,
                 xlab = "Versicherungsjahr k",
                 ylab = "Deckungskapital",
                 main = type_labels[[type]],
                 ...)
  graphics::grid(col = "grey85")
  graphics::abline(h = 0, lty = 2, col = "grey55")

  invisible(res)
}

# Helper for curve plots
plot_curve <- function(fn, ylab, title, type, x, n, i, due, sum_insured,
                       premium_type, table, col, lwd, ...) {
  type <- match.arg(type, insurance_types)

  if (type == "annuity_certain") {
    if (length(n) == 1 && is.infinite(n)) n <- 1:30
    if (length(n) <= 1) stop("Pass a vector of n values for annuity_certain.")
    grid_vals <- n
    xlab <- "Laufzeit n (Jahre)"
    vals <- sapply(n, function(nj) {
      fn(type, NULL, nj, i, due, sum_insured, premium_type, table)
    })
  } else if (length(x) > 1) {
    grid_vals <- x
    xlab <- "Eintrittsalter x"
    vals <- sapply(x, function(xj) {
      fn(type, xj, n, i, due, sum_insured, premium_type, table)
    })
  } else if (length(n) > 1) {
    grid_vals <- n
    xlab <- "Laufzeit n (Jahre)"
    vals <- sapply(n, function(nj) {
      fn(type, x, nj, i, due, sum_insured, premium_type, table)
    })
  } else {
    stop("Provide a vector for either x or n.")
  }

  ok <- is.finite(vals) & is.finite(grid_vals)
  if (!any(ok)) stop("No finite values to plot.")

  graphics::plot(grid_vals[ok], vals[ok], type = "l", lwd = lwd, col = col,
                 xlab = xlab, ylab = ylab,
                 main = paste(title, type_labels[[type]]),
                 ...)
  graphics::grid(col = "grey85")

  invisible(data.frame(param = grid_vals, value = vals))
}

# Plot net single premiums across entry ages or durations
#' Plot Net Single Premiums across Entry Ages or Durations
#'
#' Plots the actuarial present value (Leistungsbarwert / Nettoeinmalprämie) as a
#' function of either entry age `x` or contract duration `n`.
#'
#' @inheritParams net_single_premium
#' @param x Vector of non-negative integer entry ages (default `20:65`). Ignored
#'   for `"annuity_certain"`.
#' @param n Scalar duration (or vector of durations when varying `n` instead of
#'   `x`). For `"annuity_certain"`, defaults to `1:30` if `n = Inf`.
#' @param col Line color (default `"#2e7d32"`).
#' @param lwd Line width (default `2`).
#' @param ... Additional graphical parameters passed to [graphics::plot()].
#' @return Invisibly returns a `data.frame` with columns `param` and `value`.
#' @seealso [net_single_premium()], [plot_net_premium()], [plot_reserve()]
#' @examples
#' \dontrun{
#' select_mort_table()
#' plot_net_single_premium("whole_life", x = 20:70, i = 0.02)
#' plot_net_single_premium("endowment", x = 30, n = 5:30, i = 0.02)
#' plot_net_single_premium("annuity_certain", n = 1:30, i = 0.02)
#' }
#' @export
plot_net_single_premium <- function(type, x = 20:65, n = Inf, i = 0.02,
                                    due = TRUE, sum_insured = 1,
                                    table = get_mort_table(),
                                    col = "#2e7d32", lwd = 2, ...) {
  wrapper <- function(type, x, n, i, due, sum_insured, premium_type, table) {
    net_single_premium(type, x, n, i, due, sum_insured, table)
  }
  plot_curve(wrapper, "Nettoeinmalpr\u00e4mie", "Leistungsbarwert",
             type, x, n, i, due, sum_insured, "single", table, col, lwd, ...)
}

# Plot net premiums across entry ages or durations
#' Plot Net Premiums across Entry Ages or Durations
#'
#' Plots the net premium (laufende Jahresprämie oder Einmalprämie) as a
#' function of either entry age `x` or contract duration `n`.
#'
#' @inheritParams net_premium
#' @param x Vector of non-negative integer entry ages (default `20:65`). Ignored
#'   for `"annuity_certain"`.
#' @param n Scalar duration (or vector of durations when varying `n` instead of
#'   `x`). For `"annuity_certain"`, defaults to `1:30` if `n = Inf`.
#' @param col Line color (default `"#2e7d32"`).
#' @param lwd Line width (default `2`).
#' @param ... Additional graphical parameters passed to [graphics::plot()].
#' @return Invisibly returns a `data.frame` with columns `param` and `value`.
#' @seealso [net_premium()], [plot_net_single_premium()], [plot_reserve()]
#' @examples
#' \dontrun{
#' select_mort_table()
#' plot_net_premium("term", x = 20:60, n = 20, i = 0.02)
#' plot_net_premium("endowment", x = 30, n = 5:30, i = 0.02)
#' }
#' @export
plot_net_premium <- function(type, x = 20:65, n = Inf, i = 0.02, due = TRUE,
                             sum_insured = 1,
                             premium_type = c("auto", "annual", "single"),
                             table = get_mort_table(),
                             col = "#2e7d32", lwd = 2, ...) {
  premium_type <- match.arg(premium_type)
  plot_curve(net_premium, "Nettopr\u00e4mie", "Nettopr\u00e4mie",
             type, x, n, i, due, sum_insured, premium_type, table, col, lwd, ...)
}
