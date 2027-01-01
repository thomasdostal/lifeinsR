make_test_table <- function() {
  x <- 0:101
  q <- rep(0.01, length(x))
  q[length(x)] <- 1
  lx <- numeric(length(x))
  lx[1] <- 100000
  for (j in seq_len(length(x) - 1)) {
    lx[j + 1] <- lx[j] * (1 - q[j])
  }
  dx <- lx * q
  Lx <- c(lx[-length(lx)] - 0.5 * dx[-length(dx)], 0.5 * lx[length(lx)])
  Tx <- rev(cumsum(rev(Lx)))
  ex <- Tx / lx
  data.frame(x = x, qx = q, lx = lx, dx = dx, Lx = Lx, Tx = Tx, ex = ex)
}

test_that("annuity_certain closed forms and i = 0 work", {
  i <- 0.01
  n <- 15
  expected_imm <- (1 - (1 + i)^(-n)) / i
  expected_due <- expected_imm * (1 + i)

  expect_equal(
    net_single_premium("annuity_certain", x = NULL, n = n, i = i, due = TRUE),
    expected_due
  )
  expect_equal(
    net_single_premium("annuity_certain", x = NULL, n = n, i = i, due = FALSE),
    expected_imm
  )
  expect_equal(
    net_single_premium("annuity_certain", x = NULL, n = n, i = 0),
    n
  )
})

test_that("endowment decomposition and annuity identities hold", {
  tbl <- make_test_table()

  a_end  <- net_single_premium("endowment", x = 20, n = 15, i = 0.01, table = tbl)
  a_term <- net_single_premium("term", x = 20, n = 15, i = 0.01, table = tbl)
  a_pure <- net_single_premium("pure_endowment", x = 20, n = 15, i = 0.01, table = tbl)
  expect_equal(a_end, a_term + a_pure, tolerance = 1e-12)

  # i = 0 endowment must pay 1 regardless of mortality
  expect_equal(
    net_single_premium("endowment", x = 20, n = 15, i = 0, table = tbl),
    1
  )

  # Due vs. immediate annuity identities
  ta_due  <- net_single_premium("term_annuity", x = 40, n = 20, i = 0.02, due = TRUE, table = tbl)
  ta_im19 <- net_single_premium("term_annuity", x = 40, n = 19, i = 0.02, due = FALSE, table = tbl)
  expect_equal(ta_due, 1 + ta_im19, tolerance = 1e-12)

  wla_due <- net_single_premium("whole_life_annuity", x = 40, i = 0.02, due = TRUE, table = tbl)
  wla_imm <- net_single_premium("whole_life_annuity", x = 40, i = 0.02, due = FALSE, table = tbl)
  expect_equal(wla_due, 1 + wla_imm, tolerance = 1e-12)
})

test_that("equivalence principle, scaling, and reserves are consistent", {
  tbl <- make_test_table()
  i <- 0.01
  d <- i / (1 + i)

  nsp <- net_single_premium("endowment", x = 20, n = 15, i = i, table = tbl)
  np  <- net_premium("endowment", x = 20, n = 15, i = i, table = tbl)
  a_dot <- (1 - nsp) / d
  expect_equal(np * a_dot, nsp, tolerance = 1e-12)

  expect_equal(
    net_premium("endowment", x = 20, n = 15, i = i, sum_insured = 100000, table = tbl),
    100000 * np
  )
  expect_equal(
    net_premium("endowment", x = 20, n = 15, i = i, premium_type = "single", table = tbl),
    nsp
  )
  expect_equal(
    net_premium("endowment", x = 20, n = 1, i = i, table = tbl),
    1 / (1 + i)
  )

  r_end  <- net_premium_reserve("endowment", x = 40, n = 20, i = 0.03, table = tbl)
  r_term <- net_premium_reserve("term", x = 40, n = 20, i = 0.03, table = tbl)
  r_pure <- net_premium_reserve("pure_endowment", x = 40, n = 20, i = 0.03, table = tbl)
  expect_equal(unname(r_end[1]), 0)
  expect_equal(unname(tail(r_end, 1)), 1)
  expect_equal(unname(r_term[1]), 0)
  expect_equal(unname(tail(r_term, 1)), 0, tolerance = 1e-12)
  expect_equal(r_end, r_term + r_pure, tolerance = 1e-12)

  r_sp <- net_premium_reserve("endowment", x = 20, n = 15, i = i,
                              premium_type = "single", table = tbl)
  expect_equal(unname(r_sp[1]), nsp)
  expect_equal(unname(tail(r_sp, 1)), 1)
})

test_that("invalid inputs raise informative errors", {
  tbl <- make_test_table()

  expect_error(net_single_premium("endowment", x = -5, n = 10, i = 0.02, table = tbl),
               "non-negative integer")
  expect_error(net_single_premium("endowment", x = 20, n = 10, i = -1, table = tbl),
               "greater than -1")
  expect_error(net_single_premium("endowment", x = 20, n = 10, i = 0.02,
                                  sum_insured = -100, table = tbl),
               "non-negative")
  expect_error(net_premium_reserve("endowment", x = 20, n = 15, k = 20, i = 0.01, table = tbl),
               "k cannot exceed n")
  expect_error(net_single_premium("whole_life", x = 40, n = 20, i = 0.02, table = tbl),
               "n = Inf")
  expect_error(net_single_premium("whole_life_annuity", x = 40, n = 20, i = 0.02, table = tbl),
               "n = Inf")
})
