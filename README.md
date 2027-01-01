# lifeinsR

`lifeinsR` computes actuarial present values, net single and level annual premiums, and prospective mathematical reserves (Deckungskapital) for standard single-life insurance products in R.

## Current Limitations

`lifeinsR` (`0.1.0`) currently covers immediate, standard single-life contracts only. It does **not** yet include:

* **Deferred annuities** (*aufgeschobene Renten*) or deferred insurance contracts
* Expense loadings, profit margins, or gross premiums (net basis only)
* Joint-life contracts, varying/increasing sums insured, or fractional (monthly/quarterly) payments
* Mortality table loaders for sources other than Statistik Austria

> **Scope:** Mortality table loading is currently hardcoded for **Statistik Austria** mortality table files (*Ausführliche Sterbetafel*, `.xlsx` / `.ods`).

## Installation

You can install the development version from GitHub using `remotes`:

```r
# install.packages("remotes")
remotes::install_github("thomasdostal/lifeinsR")
```

*(Alternatively, with `pak`: `pak::pak("thomasdostal/lifeinsR")`.)*

## Supported Insurance Types

Available contract identifiers are stored in `insurance_types` (with German labels in `type_labels`):

| Type | Description | Notes |
|---|---|---|
| `"pure_endowment"` | Pure endowment (*Erlebensversicherung*) | Finite `n` |
| `"term"` | Term life insurance (*Ablebensversicherung*) | Finite `n` |
| `"endowment"` | Endowment insurance (*Gemischte Versicherung*) | Finite `n` |
| `"whole_life"` | Whole life insurance (*Ewige Ablebensversicherung*) | Requires `n = Inf` |
| `"annuity_certain"` | Annuity certain (*Zeitrente*) | Uses `x = NULL`, finite `n` |
| `"term_annuity"` | Temporary life annuity (*Temporäre Leibrente*) | Finite `n` |
| `"whole_life_annuity"` | Whole life annuity (*Lebenslange Leibrente*) | Requires `n = Inf` |

## Quick Example

```r
library(lifeinsR)

# 1. Load a Statistik Austria mortality table file and inspect the active table
# select_mort_table()   # interactive selection, or load directly:
# tbl <- load_mort_table("path/to/sterbetafel.xlsx", sheet = "2014", sex = "unisex")
head(get_mort_table(), 3)

# 2. Core survival/death probabilities and present values (2014 unisex active)
tpx(20, 15)                           # 0.9934465
tqx(20, 15)                           # 0.006553516
annuity_certain_pv(15, 0.01)          # 14.00370 (due = TRUE)

# 3. Net single premium, annual level premium & prospective reserve
#    Example: 15-year endowment, age 20, i = 1% (sum insured = 1 vs. 100,000)
net_single_premium("endowment", x = 20, n = 15, i = 0.01)
# [1] 0.8617125

net_premium("endowment", x = 20, n = 15, i = 0.01, sum_insured = 100000)
# [1] 6169.615

net_premium("endowment", x = 20, n = 15, i = 0.01, premium_type = "single")
# [1] 0.8617125

# Prospective reserves for k = 0, ..., 15 (or pass a specific k, e.g. k = 5)
res <- net_premium_reserve("endowment", x = 20, n = 15, i = 0.01)
res[c("0", "5", "10", "15")]
#        0        5       10       15
# 0.000000 0.316367 0.649374 1.000000

# Whole life contracts require n = Inf
net_single_premium("whole_life", x = 40, i = 0.02)
net_single_premium("whole_life_annuity", x = 65, i = 0.02)

# 4. Switching between mortality bases (for the loaded workbook)
switch_mort_table_sex("male")
net_premium("term", x = 40, n = 20, i = 0.02)     # 0.003375229 (2014 table)

switch_mort_table_sex("female")
net_premium("term", x = 40, n = 20, i = 0.02)     # 0.001803278 (2014 table)

switch_mort_table_sex("unisex")
# Also available: switch_mort_table_sheet("2014"), switch_mort_table_general()

# 5. Plotting helpers
plot_net_single_premium("endowment", x = 20:60, n = 15, i = 0.02)
plot_net_premium("term", x = 20:60, n = 15, i = 0.02)
plot_reserve("endowment", x = 40, n = 20, i = 0.04)
```

## Key Actuarial Assumptions

* **Net basis:** All premiums and reserves exclude acquisition expenses, administrative loadings, profit margins, and safety loadings.
* **Equivalence principle:** Level annual net premiums satisfy $P = A / \ddot{a}$ (or $A / a$ for `due = FALSE`).
* **Hard close at age 101:** Statistik Austria life tables end with an open-ended `101+` age group (where $q_{101} < 1$, e.g. `0.4162941` in the 2014 unisex table). `lifeinsR` hard-closes the mortality table at age 101 (effectively setting $q_{101} = 1$).
  * At typical entry ages this difference is negligible.
  * At very high ages (around 90+), `whole_life_annuity` is slightly understated and `whole_life` slightly overstated relative to an open-ended tail (e.g., `net_single_premium("whole_life_annuity", x = 101, i = 0.02)` equals `1.0`, and `endowment(90, 20)` coincides with `whole_life(90)`).
* **Custom tables:** You can pass a custom `data.frame` directly via the `table` argument to pricing and reserving functions, using columns `x`, `qx`, `lx`, `dx`, `Lx`, `Tx`, and `ex`.
* **Out-of-range inputs:** Negative interest rates with `i > -1` are accepted; `i <= -1`, negative `x`, negative `sum_insured`, `k > n`, and finite `n` on whole-life contracts throw errors, while `net_premium(..., n = 0)` and ages above `101` return `NA`.

## Data Source

Mortality table format and reference values are based on **Statistik Austria** (*Ausführliche Sterbetafel*). If you redistribute original Statistik Austria data files, please review and comply with Statistik Austria's current terms of use and attribution requirements.

## Testing

```r
devtools::test()
devtools::check()
```

The test suite (`tests/testthat/test-actuarial.R`) uses a self-contained synthetic mortality table, so tests run cleanly without requiring local Excel/ODS files.

## AI Assistance

Parts of this package—including code review, roxygen2 documentation, unit tests, and debugging—were developed with the assistance of AI tools. All actuarial formulas and numerical outputs were verified against reference values derived from Statistik Austria mortality tables.

## License

MIT — see [LICENSE](LICENSE) for details.
