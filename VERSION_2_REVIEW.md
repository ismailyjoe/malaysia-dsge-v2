# Malaysia DSGE Version 2 — build and validation review

## Status

Version 2 is a separate research application. It adds aggregate investment/capital and observed employment to the structural macro model, with a linked detailed Federal Government cash-accounting module. The fiscal heads are calibrated projections, not separately estimated DSGE relationships.

Each fit uses four chains. An initial 30,000-step run discards 12,000 warmup steps; continuation then uses 2,000 additional warmup steps and 10,000 retained steps with an exact Metropolis-within-Gibbs update for the foreign-inflation shock scale. Combined retained draws total 112,000 per fit (28,000 per chain). The continuation preserves the same prior and likelihood. There are 24 estimated parameters and 12 macro observables. New structural bridge coefficients remain fixed assumptions.

| Fit | Window | Max R-hat | Min bulk ESS | Min tail ESS | Screen |
|---|---|---:|---:|---:|---|
| Current | 2015 Q2–2026 Q3 | 1.0050 | 1008 | 926 | Pass |
| Holdout | 2015 Q2–2023 Q4 | 1.0063 | 1106 | 1959 | Pass |

The screen requires every estimated parameter to have rank-normalised split R-hat <1.01 and bulk/tail ESS >=400. Initial attempts exposed extreme low-probability starts that left some chains stuck. The optimizer was changed to compare multiple starting points, including pilot-state initialization vectors, using the same prior and likelihood. Fresh chains started in a dispersed neighbourhood within 8 log-posterior units of the selected mode, and both fits were rerun. The published diagnostics above are for the new runs; failed-attempt diagnostics are retained separately. Convergence is not evidence of causal identification or forecast superiority.

The one-quarter GDP and OPR forecasts beat their simple benchmarks. Consumption, investment and employment forecasts have higher one-quarter errors than their benchmarks. This is mixed evidence, not a demonstrated overall forecast improvement. Individual fiscal-head forecasts remain unvalidated.

## Macro forecast validation

Fixed posterior and training transformations through 2023 Q4, expanding information over the latest data vintage through 2026 Q3. This is not a real-time-vintage test. Errors are percentage points of quarterly growth/inflation, and annualised percentage points for OPR.

| Series | Horizon | Targets | Version 2 RMSE | Simple benchmark RMSE |
|---|---:|---:|---:|---:|
| GDP | 1 | 11 | 0.793 | 0.947 |
| GDP | 4 | 8 | 0.827 | 0.858 |
| GDP | 8 | 4 | 0.919 | 0.984 |
| CPI | 1 | 11 | 0.248 | 0.192 |
| CPI | 4 | 8 | 0.317 | 0.192 |
| CPI | 8 | 4 | 0.296 | 0.213 |
| OPR | 1 | 11 | 0.061 | 0.069 |
| OPR | 4 | 8 | 0.113 | 0.173 |
| OPR | 8 | 4 | 0.290 | 0.250 |
| Consumption | 1 | 11 | 2.414 | 0.559 |
| Consumption | 4 | 8 | 1.174 | 0.386 |
| Consumption | 8 | 4 | 0.799 | 0.463 |
| Real GFCF | 1 | 11 | 4.768 | 3.070 |
| Real GFCF | 4 | 8 | 2.502 | 2.108 |
| Real GFCF | 8 | 4 | 2.042 | 2.044 |
| Employment | 1 | 11 | 0.463 | 0.372 |
| Employment | 4 | 8 | 0.385 | 0.195 |
| Employment | 8 | 4 | 0.209 | 0.133 |
| GDP deflator | 1 | 11 | 1.393 | 1.299 |
| GDP deflator | 4 | 8 | 1.467 | 1.438 |
| GDP deflator | 8 | 4 | 1.939 | 1.891 |

The benchmark uses an AR(1) growth/inflation forecast or the latest OPR. Long-horizon scores have few targets. The cash-account module is not covered by these macro scores; its fiscal projections have not been independently forecast-validated.

At horizon 1, Version 2 has lower error than its simple benchmark for: GDP, OPR.

## Fiscal accounting coverage

Revenue components include corporate, petroleum, individual and other direct taxes; indirect taxes; non-tax receipts; and non-revenue receipts. Operating heads include emoluments, retirement, debt service, supplies/services, subsidies/social assistance, grants/transfers and other spending. Development heads cover defence, economic services, social services and administration.

Source fiscal observations end in 2026 Q2 while macro/employment reach 2026 Q3. The first missing fiscal quarter is labelled a nowcast using observed macro data. Future tables are central-path conditional projections. Values are nominal RM million in CSVs and RM billion in the application. Debt/GDP uses end-quarter debt over trailing four-quarter nominal GDP.

| Source check | Quarters | Maximum absolute difference (RM million) |
|---|---:|---:|
| balance_residual | 45 | 2 |
| financing_residual | 45 | 1 |
| revenue_reconciliation | 45 | 3 |
| oe_reconciliation | 45 | 2 |
| de_reconciliation | 45 | 5 |

Published totals are retained, with explicit reconciliation lines. Historical COVID-19 Fund spending is included in the balance identity. Historical stock-flow adjustment is observed debt change plus overall balance; it is not forced to zero. Forward stock-flow adjustments and new COVID-19 Fund spending are assumed zero.

## Fixed assumptions and calibration

| Parameter | Value | Source |
|---|---:|---|
| beta | 0.99782 | Training-window data calibration |
| sigma | 1 | Fixed modelling assumption |
| labor | 1 | Fixed modelling assumption |
| eta | 1 | Fixed modelling assumption |
| eta_x | 0.85 | Fixed modelling assumption |
| share_g | 0.12144 | Training-window data calibration |
| share_x | 0.24 | Fixed modelling assumption |
| trade | 0.3 | Fixed modelling assumption |
| premium | 0.02 | Fixed modelling assumption |
| debt_g | 0.25 | Fixed modelling assumption |
| debt_tax | 0.2 | Fixed modelling assumption |
| rho_tech | 0.8 | Fixed modelling assumption |
| rho_markup | 0.5 | Fixed modelling assumption |
| rho_risk | 0.75 | Fixed modelling assumption |
| capital_share | 0.3 | Fixed modelling assumption |
| depreciation | 0.025 | Fixed modelling assumption |
| investment_cost | 4 | Fixed modelling assumption |
| share_i | 0.21643 | Training-window data calibration |
| rho_investment | 0.6 | Fixed modelling assumption |
| rho_employment | 0.7 | Fixed modelling assumption |
| employment_elasticity | 0.6 | Fixed modelling assumption |
| rho_fiscal | 0.65 | Fixed modelling assumption |
| share_de | 0.03939 | Training-window data calibration |
| share_transfers | 0.025473 | Training-window data calibration |
| share_directtax | 0.087326 | Training-window data calibration |
| capex_investment_fraction | 0.6 | Fixed modelling assumption |
| transfer_mpc | 0.3 | Fixed modelling assumption |

Capital-share, depreciation, adjustment-cost and employment parameters above are explicit assumptions. Federal DE differs from national GFCF; the marginal DE-to-GFCF fraction is not estimated. Transfers/tax collections use a calibrated income-to-demand wedge, not complete heterogeneous-household microfoundations or statutory tax-rate changes. The fiscal module initially passes through 5% of the OPR difference into the effective refinancing cost each quarter. It does not estimate a yield curve, instrument-level rollover schedule or foreign-currency valuation effects.

The core fiscal stabilisation index is not the nominal debt stock. The detailed accounting debt does not feed back into the macro core in this release. The documented separation must be preserved in interpretation.

## Verification

Independent checks cover household and capital Euler equations, capital accumulation, production, goods-market clearing, employment adjustment, official source units and mappings, budget/primary balance identities, gross/net DE, debt stock-flow consistency, and the anticipated OPR-baseline constraint. The Shiny application is checked for investment/employment forecasts, fiscal tables and exports, stale-input detection, charts and capital IRFs. PNG outputs are 1800 by 1100 pixels. Windows/desktop clipboard integration has not been exercised here.

## Figures

![Macro forecasts](results/version2-macro.png)

![Conditional fiscal projection](results/version2-fiscal.png)

## Run

Extract the Version 2 archive into its own folder, set the RStudio working directory there, run `shiny::runApp(".", host="127.0.0.1", launch.browser=TRUE)` ; the web edition loads `results/fit.rds` automatically. Run Forecast or Scenarios before using Fiscal accounts.
