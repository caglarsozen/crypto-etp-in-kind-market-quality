# NAV calculations and sample definitions

Python 3.12.16 was used for the calculations. All dates below refer to 2025 except the end of the full panel. Original tables remain in the parent tables directory. The script reads the full common calendar before forming a tracking gap.

## Reading the July indicator

Early means registration effective on 31 July 2025. For ETHA this is a registration marker even though the prospectus and 5 August report record no in-kind agreement. The September-quarter report names Virtu as of the report date in November. We leave the agreement date and first order unknown. See sources.csv for the participant evidence.

In the full model the ETHA marker is one from 31 July. In the regression through 30 September the early-by-post interaction for ETHA is zero through 30 July. We omit 31 July and set the interaction to one on all 42 deviation dates from 1 August and all 41 tracking dates from 4 August. These dates include sessions without a documented agreement. The September cutoff addresses the status of HODL and ETHV only.

## Same-asset comparisons

For each fund, the signed premium p is expressed in basis points (bp). The absolute deviation is |p|. The tracking gap is 10,000 times the absolute first difference in log(1 + p/10,000) over consecutive sessions. Equal weights apply to IBIT and BITB against HODL, and ETHA and ETHW against ETHV. A positive contrast means the early group's mean absolute outcome increased relative to its comparator. The sign alone says nothing about the change in either level.

- References ending 30 July start on 17 July, 2 July and 3 June for 10, 20 and 40 outcomes.
- References ending 28 July start on 15 July, 30 June and 30 May for 10, 20 and 40 outcomes.
- The event day, 31 July, is excluded. Absolute deviations cover 1 August–26 September (40 sessions). Post-event tracking changes end on 4 August–26 September (39 sessions), beginning with 1 August to 4 August. Pre-event counts refer to the dates of outcomes, with the preceding common session used for the first difference.
- The ten-session choice emphasizes the most recent two trading weeks. It has greater exposure to individual sessions. The 28 July cutoff excludes both the regulatory decision date and the following session. All six baselines use the same post observations per outcome.

fund_means.csv gives each fund's pre and post averages. contrasts.csv gives their group means and the two differences. post_variation.csv summarizes the raw early-minus-comparator gap, with sample standard deviations. The daily Figure 3 series is centered on the ten sessions ending 30 July. Centering shifts levels while preserving dispersion.

## Fixed effects

All NAV fits are balanced six-fund regressions with fund and date fixed effects. The first four funds in model_inputs.csv belong to the early cohort. Each fund column is its inside mean minus its outside mean. The regression coefficient equals the mean of these differences among early funds minus the mean among late funds.

- full_markers covers 2 January 2025–18 September 2026. Inside means 31 July through 19 November inclusive. The two markers differ on these 79 dates. Outside includes the period before either marker and the period after both. The continuous tracking series starts on 3 January and retains transitions around the markers. This is a regression on documentation dates. The 1 October–19 November operating status is unknown.
- july_to_september uses 2 January through 30 September, with the event day omitted. The pre period ends 30 July. Inside starts on 1 August for deviations and on 4 August for tracking. This restricted comparison excludes the uncertain interval. It estimates a July-period difference with a different reference population of dates.
- july_window uses the displayed 3 June–26 September sessions with the same exclusions. Its estimates equal the average of the two 40-session contrasts ending 30 July. Both raw two-way variances are negative in this short window. The table retains their values and leaves standard errors and interval endpoints empty. No positive variance was substituted.

For an observation let x be the two-way demeaned marker and u the fitted residual. Its influence is x u divided by the sum of squared x. The date_ss column sums squared within-date totals of influence. The cell_ss column sums squared individual influences. Fund totals follow from the six differences. The two-way variance is the sum of squared fund totals plus date_ss minus cell_ss, times (6/5)(N−1)/(N−2). The conventional interval uses the t quantile with five degrees of freedom. The aggregate check takes the date and cell components as inputs. The panel workflow recalculates both components.

## Fund-level Webb check

For this balanced design the residualized marker is the product of centered early status and centered inside status. A regression of each fund's inside-minus-outside difference on an intercept and early membership therefore gives the same slope and fund-cluster scores as the full regression. Under a zero slope, the restricted residual differences are those six differences minus their grand mean. Multiply each by one fund weight, re-center, refit the slope and recompute a fund-clustered t statistic. The common degrees-of-freedom factor cancels in the comparison.

Enumerate the Cartesian product of the six equiprobable values ±sqrt(1/2), ±1 and ±sqrt(3/2) over six funds. The two-sided p-value counts absolute t statistics at least as large as the observed one, including ties within 1e−10, and divides by 46,656. Enumeration removes simulation error conditional on these weights. There are three sponsors and one sponsor accounts for both late funds. Dependence within sponsor and time-varying sponsor shocks remain unresolved. This calculation is separate from the original 9,999-draw spread procedure. See Webb (2023), doi 10.1111/caje.12661, and MacKinnon and Webb (2018), doi 10.1111/ectj.12107.

## Sensitivity to ETHA membership

ether_without_etha.csv uses the same two pre-event cutoffs, three lengths, 40 post-event deviations and 39 strictly post-event tracking pairs. Each contrast is the change in ETHW minus the change in ETHV. The script verifies both ten-session contrasts ending 30 July against the original BlackRock omission for Ether.

panels_without_etha.csv uses the inside-minus-outside changes for the original date sets from model_inputs.csv. For each outcome write d(f) for this change at fund f. The two calculations are descriptive.

- The five-fund fixed-effects coefficient is mean[d(IBIT), d(BITB), d(ETHW)] minus mean[d(HODL), d(ETHV)]. Bitcoin accounts for two thirds of the July group and one half of the November group.
- The equal-asset contrast averages the two differences with weights of one half each. The Bitcoin difference is mean[d(IBIT), d(BITB)] minus d(HODL). The Ether difference is d(ETHW) minus d(ETHV).

Neither calculation shifts a marker or estimates the agreement date. The conventional intervals and enumerated tests in estimates.csv apply to the six-fund designs only. The omission exercises use the NAV panel. The eight-fund spread panel retains the registration classification.
