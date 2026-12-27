# Execution guide and provenance

## Reference environment

The lockfile records the R packages installed for this reconstruction, including renv 1.1.2, brms 2.23.0, cmdstanr 0.9.0, rstan 2.32.7 and StanHeaders 2.32.10. The local environment reported CmdStan 2.39.0. A historical compiler version for every saved fit was unavailable. CmdStan must be installed separately for Bayesian fitting. System requirements include a C++ toolchain, GNU Make, Cairo, Liberation Sans and, for legacy exports, Graphviz and fonts specified in the original scripts. The test system ran Debian 13 and R 4.5.0. Restoring the lockfile requires repositories that still provide the recorded versions. No clean installation from the network was tested.

## Aggregate execution

Run the public mode described in the README. All output is written to the ignored build directory. The master script checks the 12 reported model rows against the full set of 13 outcomes and verifies the primary sample, events and rounded estimate. The renderer reads the aggregate counts, category estimates, Wald statistics, tipping grid, final DAGs and histogram bins. It checks every graph edge in both directions. The final versions in results/figures supersede earlier figures created as intermediate products by the analytical scripts. Plot labels use US English. No numerical estimation occurs in this mode.

The anonymous numerical tables Detalle, Wald and Sensibilidad were exported from the approved final workbook. Modelos came from the post hoc results workbook. No Excel files are included. PPC_bins contains only aggregated histogram heights and lower boundaries in percent. The final graphics code integrates the corrected Figure S1. The earlier DAG generated in the analytical workflow is retained for historical comparison. The original figure script for continuous dose and the earlier Poisson predictive plot are not the final figure sources.

## Restricted execution

Run these modes only in a fresh secure copy with authorized inputs. Never distribute generated reports, model objects, logs or working directories. Files in results/ remain reference values. Use the R environment specified in the README, with its library on the search path for child Rscript processes.

1. Run `Rscript reproducibility/run.R frequentist` to execute scripts 01–04 in order, followed by revision_q1/09_ejecutar.R and revision_q1/10_final.R. The review loads the archived E-values and Z35.6 summaries for its historical cross-reference. This mode does not refit the Bayesian models.
2. Alternatively, run `Rscript reproducibility/run.R full` in another fresh copy for 01–04, 05_sensibilidad, 06_tablas_figuras, 07_paquete_redaccion, 07_figura1_flujo, 09_figure3_tipping_EN, 10_figureS1_dag_EN, 12_bernoulli_refit_ppc and the post hoc review. Script 12 fits the Bernoulli model. This path requires the raw CSV in addition to both cleaned files. No fitted model is bundled.
3. Helpers 00_funciones, 00_tabla1 and 06_variacion_temporal are sourced by their calling scripts. The post hoc driver calls steps 05–08 in a shared session. Historical inventory-only steps 02 and 03 in revision_q1 are excluded to prevent exports of raw field contents. The audit script omits individual clinical details and an example date pair from the report text. No model code was changed.
4. Review the generated diagnostics before interpreting any differences. Simulation and rendering may vary across compilers or graphics libraries. Rebuild the archived English figures separately with public mode. Its inputs remain the frozen aggregate exports.

## Validation boundary

The controlled rerun checked the original cleaned-input cohort construction and all 13 frequentist result rows. It compared 37 post hoc model rows, four global Wald tests, 28 categorical estimates including references and three duplicate-group sensitivity rows against the saved workbooks. The five TIFF files rendered from aggregate inputs matched the archived files byte for byte on the test system. The archived Bayesian estimates were not refitted for this release audit. The submitted manuscript was unavailable for direct line-by-line verification. No assertion of agreement beyond the checked project outputs is intended.
