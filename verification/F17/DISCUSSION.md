# F-17 Dependency lookup and minimum R version

## Qualtrics distribution from a fresh session

At `2bd7967`, a direct call to `distribute_qualtrics_survey()` failed on R 4.4.2 immediately after loading the installed package. Its expiration calculation called `months(1)`, which resolved to base R's generic. The numeric method becomes available when lubridate loads. In a fresh process with lubridate's namespace loaded, the same helper reached the intercepted HTTP POST. Each test used a dummy token and intercepted every request. [Distribution helper](../../R/Qualtrics_Helper_Main.R#L301), [probe](check_clean_session.R), and [results](clean-session.log).

The weekly sender, monthly sender and weekly reminder each call `lubridate::floor_date()` before invoking the distribution helper. At the time of the finding, the F-08 distribution tests also loaded lubridate explicitly. These code paths explain why their executions could succeed while the direct helper call failed. [Weekly sender](../../R/Qualtrics_Weekly_SendSurvey.R#L90), [monthly sender](../../R/Qualtrics_Monthly_SendSurvey.R#L80), and [weekly reminder](../../R/Qualtrics_Weekly_SendReminder.R#L103).

The three CSV helpers also called `months(1)` unqualified. They each called `lubridate::floor_date()` first. In the separate archive probe, all three produced the expected April filenames with lubridate absent at session start. The `days()` and `cur_column()` calls flagged in the initial finding were already qualified. [Results](clean-session.log).

The user approved correcting the month calls and checking the codebase for similar dependency lookups. The four call sites now use `lubridate::period(months = 1)`. In a fresh process it creates the same calendar-month period as the numeric `months(1)` method. The broader audit also covered the package and report R code's standard-library calls and dependency declarations. [lubridate period documentation](https://lubridate.tidyverse.org/reference/period.html) and [resolution](RESOLUTION.md).

## Minimum R version

The archive rewrite in F-15 removed the three production `%||%` calls flagged in the original review. Base R added the operator in R 4.4.0. The manuscript draft specifies R 4.2.0 or later, and `DESCRIPTION` has no R version floor. Verification ran on R 4.4.2, so the draft's R 4.2 claim still needs verification. [The R Journal release notes](https://journal.r-project.org/news/RJ-2023-4-core/), [draft evidence](../DOCUMENTATION_EVIDENCE.md#conflicting-information-and-suspected-defects), and [DESCRIPTION](../../DESCRIPTION).

The installed dependency graph for `5288d64` contained 138 installed packages. The installed `MASS` 7.3-61, pulled in by `ggforce`, declares R 4.4.0 or later. The same R floor appears in the current CRAN release of `MASS`. Verifying the draft's R 4.2 minimum requires execution on that release with a separate library of compatible dependencies. [Audit script](check_r_version_metadata.R), [recorded output](minimum-r-metadata.log), and [CRAN MASS metadata](https://cran.r-project.org/web/packages/MASS/index.html).

On December 11, 2026, the user approved R 4.4.2 as the package minimum. `DESCRIPTION` declares the requirement in `Depends`. A separate note in `human_doc` records the decision for readers of the draft. [Decision note](<../../human_doc/CoAirSensor minimum R version.txt>), [verification](RESOLUTION.md#declare-r-442-as-the-package-minimum), and [Writing R Extensions](https://cran.r-project.org/doc/manuals/r-release/R-exts.html#Package-Dependencies).

## Reproduce the probes

Install the tracked package files at `2bd7967` into a scratch library with `R CMD INSTALL`. Run each mode in a fresh process.

```powershell
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F17/check_clean_session.R $f17Library qualtrics
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F17/check_clean_session.R $f17Library qualtrics-loaded
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F17/check_clean_session.R $f17Library archives
```
