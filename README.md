# Obstetric psychoprophylaxis and maternal and neonatal outcomes

Santiago Vasco-Morales and Paola Toapanta-Pinta

This repository accompanies a retrospective cohort study at Hospital General Docente de Calderón, Ecuador, from 2018 through 2023. We examined the association between recorded psychoprophylaxis and cesarean delivery, episiotomy, postpartum hemorrhage and early skin-to-skin contact. The unit of analysis was an obstetric event. The initial cohort comprised 23,613 events. The primary model included 17,612 complete cases and 3,175 cesarean deliveries. The adjusted risk ratio was 0.86 (95% CI 0.79–0.93). Unmeasured parity, selection at term and possible exposure misclassification limit causal interpretation.

## Reproduce the aggregate results

Use a clean working copy. Start in the repository root. The reference environment used R 4.5.0 on Debian 13. Install renv 1.1.2 if necessary. From an R session run

```r
renv::restore(project = ".", lockfile = "renv.lock", prompt = FALSE)
renv::load(".")
source("reproducibility/run.R")
```

With the recorded packages already on the R library path, the equivalent command is `Rscript --vanilla reproducibility/run.R public`. The script checks the reported tables and denominators, validates the final DAG edge lists and reconstructs all five figures under `build/`. It reads only aggregate inputs. Use Cairo graphics and Liberation Sans. On a system with GNU coreutils, verify the distribution from the repository root with `sha256sum -c MANIFEST_SHA256.txt`.

## Contents

| Path | Content |
| --- | --- |
| scripts/ | Original R analysis code, including the post hoc review in revision_q1 |
| data/README.md | Restricted inputs and access process |
| documentation/ | Variable definitions, model specifications, reproducibility limits and final DAGs |
| parametros/ | Aggregate external sensitivity parameters and provenance |
| results/tables/ | Approved aggregate estimates, diagnostic results and figure inputs |
| results/figures/ | Final English figures, PDF and TIFF |
| reproducibility/ | Master script and aggregate renderer |

The original Spanish variable names and table labels preserve the mapping to the analysis code. See [Methods](documentation/METHODS.md), [Dictionary](documentation/DICTIONARY.md) and [Execution guide](documentation/REPRODUCIBILITY.md). Model fitting requires local access to the restricted inputs. The raw-to-clean conversion was unavailable.

## Data and code availability

The study code and selected aggregate results have been prepared for controlled release. Individual clinical records and fitted model objects are excluded. Requests for access to individual-level data should be directed to the corresponding author and require prior authorization from the hospital ethics committee (CEISH-HGDC-2024-007). No public DOI has been assigned to this package.

## Citation and rights

Vasco-Morales S, Toapanta-Pinta P. *Obstetric psychoprophylaxis and maternal and neonatal outcomes at Hospital General Docente de Calderón, 2018–2023* [computer software]. Unreleased.

See CITATION.cff for machine-readable citation information. The code uses the MIT license and original narrative documentation uses CC BY 4.0. See [LICENSE](LICENSE) for the scope of each license.
