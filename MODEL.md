# Version 2 model specification

## Architecture

A quarterly linear small-open-economy DSGE macro core is linked to a detailed Federal Government cash-accounting satellite. Twelve macro series enter the Kalman likelihood. Fiscal heads calibrate explicit shares and the accounting projection; they do not each have a separately estimated structural equation.

The extension adds aggregate investment/capital and a headcount observation bridge. It keeps the corrected household expected-inflation sign from Version 1.1. Every fitted file has a separate Version 2 calibration identifier.

## Units and fixed assumptions

Real deviations are 100 times log deviations. Model i and inflation use quarterly percentage-point/log-point units. Displayed OPR is 4*i, expressed as an annual rate. Fiscal source values and cash-account CSV amounts are nominal RM million; tables divide by 1000 for RM billion. Employment source counts in thousands are multiplied by 1000.

Initial fixed assumptions include capital share a=0.30, depreciation delta=0.025 per quarter, investment adjustment coefficient phi_I=4, investment-wedge persistence 0.60, headcount adjustment persistence 0.70, headcount/labour-input elasticity 0.60, fiscal-wedge persistence 0.65, marginal development-spending/GFCF bridge 0.60, fiscal income/demand bridge 0.30 and domestic export weight 0.24. These are modelling assumptions, not estimates from Malaysian micro data. Parameters and IRFs exposes them for local sensitivity; re-estimation is required for posterior robustness.

Government consumption, total investment, Federal DE, Federal subsidies/social assistance and Federal direct-tax shares are computed from the training window's nominal data. The original discount-factor calibration uses the positive mean quarterly OPR-minus-CPI real rate where available. Expenditure weights leave a residual domestic-consumption weight; this is an approximate domestic-goods exposure calibration, not a full import-use table.

## Core equations

Let h=alpha/(1-alpha), with c household consumption, q the real exchange rate, ph=-h*q domestic price relative to CPI, x exports, g government consumption, v investment, k predetermined capital, Q capital shadow value, n labour input and e employed-person deviation.

    c_home = c - eta*ph
    imports = c - eta*q
    exports = foreign_activity + eta_x*(q-ph)
    v = k + (Q + investment_wedge)/phi_I
        + capex_fraction * Federal_DE_share / investment_share * public_capex_wedge
    k_next = (1-delta)*k + delta*v
    y = residual_consumption_share*c_home + investment_share*v
        + export_share*exports + government_share*g
    n = (y - technology - capital_share*k)/(1-capital_share)
    e = rho_employment*lag_e + (1-rho_employment)*employment_elasticity*n
        + employment_adjustment_wedge
    mc = c/sigma + labour_disutility*n - (y-n) - ph
    rental = mc + ph + y - k
    c = E(c_next) - sigma*(i-E(CPI_next)) + demand_wedge
    demand_wedge = private_demand_wedge
        + fiscal_demand_bridge/residual_consumption_share
          * (Federal_transfers_share*transfers_wedge
             - Federal_directtax_share*tax_collections_wedge)
    CPI = domestic_inflation + h*(q-lag_q)
    domestic_inflation = beta*E(domestic_inflation_next) + kappa*mc + markup
    Q = beta*(1-delta)*E(Q_next)
        + (1-beta*(1-delta))*E(rental_next) - (i-E(CPI_next))

The investment relation is a parsimonious capital-ratio adjustment-cost specification. The fiscal-capital term is a calibrated marginal bridge, not an equality between Federal DE and national public GFCF. There is one aggregate capital stock; investment is total real GFCF.

The employment bridge distinguishes headcount from labour input/hours. Its wedge can shift headcount at a given labour input; it is not an identified job-creation-program shock. Transfers/tax collections enter a reduced-form income-to-demand bridge, not a fully specified heterogeneous-household fiscal mechanism or a statutory tax-rate wedge.

Monetary policy, uncovered interest parity and net-foreign-asset accumulation retain the Version 1.1 structure. The fiscal stabilisation index in the core is an approximate closure for the government-consumption process; it is labelled **fiscal_index**, not public debt. The detailed nominal debt stock is calculated by the cash module and does not feed back into the macro core in this release.

## Observation equations

Real GDP, consumption, investment, government consumption and employment use changes in their corresponding latent levels plus training-window mean growth. OPR uses 4*i. Exchange-rate depreciation retains the relative-price observation equation. GDP-deflator inflation measures domestic-price inflation; observed deflator changes are constructed from nominal GDP divided by unadjusted real GDP. US activity, inflation and interest-rate observations are retained.

GFCF uses seasonally adjusted expenditure type e3. Employed-person growth uses the unadjusted quarterly LFS. No invented quarterly seasonal adjustment is applied to employment. Year-on-year growth compounds the relevant historical and projected quarterly log changes. Employed-person forecasts anchor to the last observed headcount.

Fourteen structural disturbances and fixed independent measurement errors allow a nonsingular likelihood over the twelve observed series. The original ten bounded behavioural parameters plus fourteen shock standard deviations are estimated (24 parameters). New capital/employment/fiscal bridge coefficients are fixed assumptions in this initial build. Pandemic variance scaling and all means use only the training window.

## Cash-accounting satellite

Historical identities retain official totals and reconcile component rounding. In particular:

    overall_balance = revenue - operating_expenditure - net_DE - COVID19_Fund
    net_DE = gross_DE - loan_recoveries
    primary_balance = overall_balance + debt_service
    closing_debt = opening_debt - overall_balance + stock_flow_adjustment

Balance is surplus-positive. The COVID-19 Fund is necessary for historical reconciliation. Historical stock-flow adjustment is observed debt change plus overall balance; it is not hidden as ordinary spending. Revenue, OE and DE component reconciliation lines preserve differences from published totals. No parent subtotal is added again as a leaf component.

Baseline fiscal heads use the latest three matching quarters' fiscal/nominal-GDP ratios within the available training window. Forecast nominal GDP combines projected real seasonally adjusted GDP, the model GDP deflator and a training-history quarterly real-GDP seasonal factor. Fiscal quarters beyond the last published fiscal data but within the observed macro sample are labelled nowcasts. Future quarters are conditional projections.

Scenario revenue links direct tax to real GDP and prices plus its policy wedge; indirect tax links to consumption and prices; non-tax revenue links to real GDP and prices; non-revenue receipts have no additional scenario elasticity. Emoluments and purchases link to government consumption and prices. Subsidies/social assistance link to the transfers wedge and prices. DE links to the capex wedge and prices. Other operating heads are price-indexed. These unit elasticities and mappings are assumptions.

Debt service equals the observed four-quarter effective debt-cost ratio applied to opening debt, plus gradual refinancing exposure to the OPR difference from baseline. The refinancing fraction is configurable, initially 0.05 per quarter. The model does not estimate a sovereign yield curve or maturity-by-instrument refinancing schedule. Future stock-flow adjustments are assumed zero, excluding additional valuation effects; historical residuals remain visible. Future COVID-19 Fund spending is assumed zero. Debt/GDP uses end-quarter debt divided by trailing four-quarter nominal GDP.

Cash tables are central-path projections assembled from macro forecast medians, not joint posterior fiscal distributions. No fiscal credible intervals are displayed. Separate fiscal forecast validation remains necessary.

## Conditional monetary-policy comparison

The retained no-additional-OPR-response option solves an anticipated finite-horizon sequence of monetary innovations, announced at the shock quarter. It holds the incremental OPR response at zero until the horizon ends, then restores the normal rule. It does not overwrite the chart or permanently set Taylor-rule coefficients to zero. The forward-looking household and capital equations are checked independently under this constraint.
