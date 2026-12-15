# Bundle the six report templates and support a custom folder

The package now installs all six templates from `inst/report-templates/`. Setup can save an existing directory as `REPORT_TEMPLATE_FOLDER`. A file in that directory overrides the bundled file with the same name. Any explicit per-call template path takes priority. Entering a blank path after choosing the setup option resets the setting to use bundled templates. Setup asks before replacing an existing setting. [Decision and original behavior](DISCUSSION.md).

The renderer stages bundled templates in a temporary directory. Instant and Qualtrics reports use their configured output paths. Both bundled and custom monthly analysis reports now go into `Analysis-Report/YYYY-MM/` under the upload root. [Monthly analysis report help](../../man/render_monthly_analysis_reports.Rd)

| Check | Result | Evidence |
| --- | --- | --- |
| Installed baseline at `1bc9fd9` | All six reports encountered missing-template errors outside the checkout | [Baseline probe](installed-template-baseline.log) |
| Defaults, setup, and rendering regressions | Four cases and 23 assertions passed. A temporary mutation that ignored configured overrides failed the intended test. | [Targeted suite](template-regression.log) and [mutation](template-mutation.log) |
| Build and isolated installation | The package archive contained all six templates and installed successfully | [Build](template-build.log) and [installation](template-install.log) |
| Installed package outside the checkout | All six defaults resolved. Both analysis templates rendered through Pandoc in HTML for the smoke test. A custom PM2.5 file overrode the bundled file, while NO2 used its bundled fallback. Installed template names and hashes matched before and after rendering. | [Probe](check_bundled_render.R) and [results](installed-template-after.log) |
| Installed monthly PDF | MQ-I14 passed 13 assertions with a scratch install. The April report had a PDF signature, the expected subtitle and both devices' IDs and site codes. The installed template inventory and hashes matched before and after rendering. | [MQ-I14 results](../TEST_SUITE/RESULTS.md#mq-i14-render-the-installed-monthly-template-locally) |
| Existing template content checks | Both analysis templates and the monthly Qualtrics template knitted with synthetic inputs. The two instant-report templates returned the expected cell colors. | [Analysis](analysis-template-knit.log) and [instant and monthly Qualtrics](report-template-knit.log) |
| Generated help | The setup topic and five report function topics passed `checkRd()` | [Generation](template-documentation.log) and [help check](template-check-rd.log) |
| Full package suite | Both the baseline and final source suites passed with existing warnings. The final suite exercised the bundled instant reports. | [Baseline suite](baseline-suite.log) and [final suite](after-suite.log) |

Build and install from an isolated copy of the source. For the installed verification, pass the scratch library and the directory containing Pandoc.

```powershell
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F01/run_tests.R $f18Source '^Report_TemplatePaths$'
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F18/check_bundled_render.R $scratchLibrary $pandocDirectory
```
