# Statistical methods

## Cohort and estimands

The cleaned master table contains 23,621 events. Six abortion or curettage records and two records without validated exposure were excluded. The recorded exposure contrasts at least one session with zero sessions. The study evaluated associations within outcome-specific populations. Repeated events for the same woman cannot be reliably identified.

The primary P2 analysis adjusted for maternal age with a three-knot restricted cubic spline, education, marital status, insurance, cultural group and year of delivery. The three secondary analyses also included recorded previous cesarean delivery. The analysis used complete cases for each model. The code selects knots within each analysis sample and applies the original sparse-category rules. The exploratory severe perineal tear analysis used a reduced adjustment set.

## Frequentist analysis

Poisson regression with a log link and HC0 sandwich covariance estimated risk ratios and two-sided 95% Wald confidence intervals. Adjusted risk differences in percentage points were standardized over the covariate distribution of the analysis sample. The primary workflow used marginaleffects and the delta method. The review used analytic gradients. Predicted risks above one are recorded in the diagnostics. The table of all 13 outcomes includes neonatal resuscitation. The original reporting code excluded this outcome from Table 2 because of concerns about implausible recording. The other 12 rows agree with the model output.

Figure 2 uses the post hoc categorical analysis. Zero sessions is the reference and the last category combines six or more. Each global Wald test evaluates the six session coefficients jointly. The original continuous spline analysis remains in script 04. The two specifications test different hypotheses. Global p values are unadjusted for multiplicity.

## Bayesian analyses

The original brms Poisson model used a log link and the primary adjustment set. The prior for the exposure coefficient was normal with mean 0 and SD 0.35. Other slopes had standard normal priors and the intercept had a Student t prior with 3 degrees of freedom, location 0 and scale 2.5. Four CmdStan chains used 2,000 iterations per chain, including 1,000 warmup iterations, and seed 20184. The original summary reports posterior intervals, effective sample sizes, convergence diagnostics and divergences.

Script 12 used a Bernoulli logit refit and the same prior families. Marginal risks were standardized over the same complete cases. The logit coefficient itself is on the log odds scale. Figure S2 uses the Bernoulli posterior predictive check with 1,000 replicated proportions per exposure group. Its aggregate bins were recovered from the archived vector histogram and checked against the recorded replicate totals. No individual draws are distributed.

## Directed acyclic graphs

DAG_A.txt and DAG_B.txt are the final dagitty definitions for cesarean delivery and episiotomy. X denotes psychoprophylaxis and Y the panel outcome. EthnicGroup is the internal name for cultural group. Parity, motivation and comorbidity are latent. The selected variables are gestational age and recorded previous cesarean delivery in A, and gestational age and delivery mode in B. Both include the risk-to-outcome and direct exposure-to-outcome edges. Panel A omits the duplicate delivery mode node. Panel B retains delivery mode and adjusts for recorded previous cesarean delivery. Under these selection and latent-variable assumptions, the fitted covariates do not form a sufficient causal adjustment set.

## Sensitivity and post hoc analyses

Script 05 evaluates exclusion criteria, prenatal care, missingness scenarios, E-values, unmeasured nulliparity, subgroup analyses and alternative outcome adjustments. Figure 3 retains the original bias factor for a binary confounder and a fixed confounder–outcome risk ratio. The corrected RR divides the observed RR by the ratio of the two exposure-specific bias terms. Each term is one plus the assumed prevalence times the excess confounder risk ratio. The original parameter transcription and source are in parametros. The reported thresholds use the original 0.1 percentage point grid.

The post hoc review varies the visit count, recorded session categories, gestational week restriction and coding of previous cesarean delivery. It also examines comorbidities, maternal intensive care and hemorrhage by delivery mode. Gestational complications and mode may follow exposure. Missing codes cannot establish absence of disease. Unrecorded parity remains unresolved. The possible duplicate analysis compared the original sample with exclusion of all 86 flagged rows and retention of the first row in each of 40 groups. No individual matches are released. The ≥6 versus 1–3 session contrast was calculated separately in memory and is absent from the saved workbooks.
