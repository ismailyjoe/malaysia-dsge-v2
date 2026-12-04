# Malaysia DSGE — Version 2

Separate research application with investment/capital, observed employment and linked detailed Federal Government cash accounts. Extract into its own folder. The Fiscal accounts module is a calibrated accounting satellite; individual fiscal heads are not jointly estimated DSGE equations.

## Run the web edition locally

Open R in this directory. Install the packages once and start Shiny:

```r
install.packages(c("shiny", "jsonlite", "posterior"), repos = "https://cloud.r-project.org")
shiny::runApp(".")
```

The bundled fit loads automatically. This is a research demonstration, not an official
Malaysian Ministry of Finance or Bank Negara Malaysia forecast. Site visitors cannot
load files from the host, refresh the data snapshot, or re-estimate the posterior.
The included Version 2 posterior, equations and data snapshot are unchanged.

## What is included

| Area | Version 2 implementation |
|---|---|
| Investment | Total real GFCF observed in estimation; aggregate capital accumulation; investment adjustment costs and a forward-looking capital-value equation |
| Employment | Observed employed-person growth; a lagged headcount response to labour input; employed-person forecasts and scenario differences in persons |
| Fiscal revenue | CITA, PITA, individual income tax, stamp/other direct taxes; indirect taxes; non-tax revenue; non-revenue receipts |
| Operating expenditure | Emoluments, retirement charges, debt service, supplies/services, subsidies/social assistance, asset acquisition, grants/transfers, other expenditure |
| Development expenditure | Defence, economic services (including agriculture, transport and utilities), social services (education, health, housing, community) and administration |
| Fiscal aggregates | Total revenue/OE, gross/net DE, loan recoveries, historical COVID-19 Fund, overall and primary balances, net financing, debt stock and stock-flow adjustments |
| Policy | Existing macro shocks plus investment/employment wedges, Federal DE, subsidies/social assistance and direct-tax collections shocks |
| Presentation | Copy chart and PNG download; forecast/scenario CSVs; fiscal-account CSVs; comparison with OPR following baseline |

## Workflow

1. **Forecast:** Run baseline. Select investment, employment, consumption or another series. Growth charts use percentages; model deviations use log points. Employment counts are persons.
2. **Scenarios:** Select shock, size and impact quarter. Rate shocks use annualised basis points. Other shocks use model log points. A fiscal collections/spending shock is not a change in a statutory tax rate or an exact RM allocation.
3. Optional: tick **Compare normal OPR response with OPR following baseline**. Scenario B follows baseline OPR over the chosen horizon; offsets are anticipated from the impact quarter. The normal rule resumes afterwards.
4. **Fiscal accounts:** Choose baseline forecast or last scenario comparison, then click **Project fiscal accounts**. Select quarter/path and download the full table. A missing fiscal quarter with observed macro data is explicitly labelled a fiscal nowcast. Later rows are conditional projections.
5. For a new scenario, refresh fiscal accounts too. A stale-input message identifies outdated projections.
6. **Parameters and IRFs:** Change fixed assumptions for local response sensitivity. These controls do not re-estimate the fit or automatically change fiscal tables. Changing estimation assumptions requires a fresh calibration; edit `default_parameters()` in `R/model.R` or supply a modified parameter vector to `training_data()`.
7. **Validation:** Inspect chain diagnostics and held-out forecast errors. Passing convergence does not establish forecast accuracy.

Every chart has Copy chart and Download PNG. Clipboard access requires a supported browser and permission; use the PNG fallback if blocked. PNGs have 1800 by 1100 pixels. Windows/desktop clipboard integration has not been exercised in this environment.

## Scope and assumptions

- The core has 12 observed macro series: the previous nine plus total real investment growth, employment growth and GDP-deflator inflation. It uses the preserved 2015–2026 macro snapshot plus the added official series. Ragged observations are retained.
- The capital share, depreciation, adjustment cost, employment adjustment and fiscal-to-demand bridges are calibrated assumptions. Their values are recorded with each fit; they are not claimed to be empirical Malaysian estimates.
- Employment headcounts are linked to labour input by an adjustment equation. This is not a search-and-matching labour-market model.
- The Federal accounts are linked to central macro paths using explicit elasticities, seasonal training-window fiscal/GDP ratios and policy wedges. This is not a fully jointly estimated fiscal DSGE, and no credible intervals are attached to individual fiscal heads.
- Federal DE and national-accounts GFCF have different coverage. The marginal DE-to-GFCF fraction is an assumption, initially 0.60. It must not be interpreted as an estimated conversion rate. Government final consumption is also distinct from Federal OE.
- Transfers and direct-tax collections enter a calibrated consumption-demand wedge; this is not a complete heterogeneous-household tax/transfer mechanism. The combined subsidies/social assistance category does not separately model administered energy prices.
- The quarterly refinancing pass-through, initially 0.05, controls gradual exposure of debt service to OPR differences. Historical debt-service/debt ratios anchor the effective cost. Full yield-curve and instrument-level rollover decisions are outside this implementation.
- Future stock-flow adjustments and new COVID-19 Fund appropriations are zero assumptions. Historical stock-flow residuals and Fund spending are retained explicitly.
- A model fiscal stabilisation index remains in the macro core. It is **not the cash-account debt stock**. Use Fiscal accounts for nominal debt, balances and financing. The satellite's detailed cash debt does not feed back into the macro core in this release.

## Data coverage and sources

Added fiscal series end in **2026 Q2**; employment and GFCF extend through **2026 Q3**. No fiscal observations are invented for the missing quarter. Sources and hashes are in `data/extension/manifest.json` and the original macro manifest.

- Federal finance: https://data.gov.my/data-catalogue/federal_finance_qtr
- Revenue: https://data.gov.my/data-catalogue/federal_finance_qtr_revenue
- Operating expenditure: https://data.gov.my/data-catalogue/federal_finance_qtr_oe
- Development expenditure: https://data.gov.my/data-catalogue/federal_finance_qtr_de
- Debt: https://data.gov.my/data-catalogue/federal_finance_qtr_debt_mat
- Employment: https://open.dosm.gov.my/data-catalogue/lfs_qtr
- GFCF/real GDP: https://open.dosm.gov.my/data-catalogue/gdp_qtr_real_sa_demand

The original macro snapshot is dated 2 December 2026; extension files were retrieved on 3 December 2026. Fiscal figures are nominal RM million, investment is real seasonally adjusted GFCF, and LFS employed persons are converted from thousands to persons. Employment data are not seasonally adjusted. The GDP deflator is derived from nominal and real unadjusted GDP; nominal-GDP projections reintroduce a historical quarterly real-GDP seasonal factor.

## Validate this release

From this directory, run `Rscript check-app.R` to exercise the bundled fit,
forecast, scenarios, fiscal accounts, exports and response charts. See
`VERSION_2_REVIEW.md` for the original estimation and holdout evidence.
