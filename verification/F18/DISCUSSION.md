# F-18 Installed package report templates

## Default paths depend on the working directory

All six report templates are in the source tree's `data-raw/` directory. The report functions look under `data-raw/` in the caller's working directory. The scratch installation at `1bc9fd9` contained none of these report templates. Each default existed from the repository root and was missing from a separate working directory. [Installed-package probe](check_installed_templates.R) and [output](installed-template-baseline.log).

The actual analysis and both instant-report entry points stopped at their template checks. Passing a valid PM2.5 path let the analysis function reach the missing default NO2 path. With Pandoc available and synthetic survey inputs, both Qualtrics report entry points reached their renderer and reported missing template files. [Analysis defaults](../../R/Analysis_CalculateMain.R#L401), [Clarity](../../R/Report_GenerateClarity.R#L71), [PurpleAir](../../R/Report_GeneratePurpleAir.R#L72), [weekly Qualtrics](../../R/Qualtrics_Weekly_GenerateReport.R#L186), and [monthly Qualtrics](../../R/Qualtrics_Monthly_GenerateReport.R#L193).

The user approved bundling the defaults and requested a setup option for a custom template folder. The report functions keep their existing per-file path arguments. When omitted, they use the configured folder's matching file or the bundled default. Rendering makes a temporary copy of an installed template because R Markdown writes intermediate files beside its input. [Resolution](RESOLUTION.md), [Writing R Extensions](https://cran.r-project.org/doc/manuals/r-release/R-exts.html#Package-subdirectories), and [R Markdown render reference](https://pkgs.rstudio.com/rmarkdown/reference/render.html).

## Reproduce the baseline

Install the tracked source into a scratch R library. Use the directory containing Pandoc and run the probe from the repository root. It switches to a temporary working directory before exercising the report entry points. Qualtrics survey responses come from stubs inside the probe.

```powershell
$env:RSTUDIO_PANDOC = $pandocDirectory
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F18/check_installed_templates.R (Get-Location).Path $scratchLibrary
```

## Installation and first-run documentation

At `4f3e8bb`, the tracked `README.Rmd` still has the R package starter text. Its installation section contains a placeholder. Its example loads `CoAirSensor` and then shows the unrelated `cars` and `pressure` datasets. The repository has no tracked generated `README.md`. A new user would need to find the R 4.4.2 minimum and setup instructions elsewhere in the source. [README source](../../README.Rmd#L16), [package metadata](../../DESCRIPTION#L21), and [setup help](../../man/setup_helper.Rd).

The package build and scratch installation already passed from a checkout. A proposed README would explain the package purpose, document that installation route and R minimum, then lead users through `library(CoAirSensor)`, `setup_helper()` and an offline first example. On December 11, 2026, the user deferred the documentation and comment updates until testing is complete. [Verified installation](template-install.log).
