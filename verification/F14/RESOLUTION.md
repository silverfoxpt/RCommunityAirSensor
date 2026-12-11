# Count covered hours in archived completeness

Clarity and PurpleAir instant reports now count distinct expected UTC hours per sensor and field. A nonmissing value in any row covers its hour once. The archive window starts at the first UTC hour of the downloaded month and ends before the first hour of the following month. The calculation excludes invalid timestamps, off-hour timestamps and rows beyond the window. The previous count-only helper interface counts distinct UTC hours across its input. Callers supply `start_time` to enforce a particular window.

The test labels duplicate ordinary-sensor observations as a synthetic edge case. The recorded April 2026 response audit showed zero ordinary-sensor duplicates. The original synthetic examples returned `Full` or a negative missing percentage. Each now reports `Miss: 25.00 %`. The report entry points also show 99.87% missing in a synthetic March archive with one covered UTC hour out of 744. [Discussion and fixture audit](DISCUSSION.md), [corrected example](archive-completeness-after.txt), and [edge-case test](../../tests/testthat/test-Archive_Completeness.R).

| Check | Result | Evidence |
| --- | --- | --- |
| Existing suite at `8f29371` | Passed | [Baseline](archive-baseline.log) |
| Regression cases on the original source | Exposed missing bounds support and inflated coverage in both actual report workflows | [Before](archive-before.log) |
| Archive regressions and report integration | Passed for the two provider helpers and both instant report entry points | [After](archive-regression.log) |
| Four isolated mutations | Tests detected duplicate counting, inclusion after the archive end, accepting off-hour rows and counting missing values | [Mutation results](archive-mutations.log) |
| Generated help | Both completeness topics passed `checkRd()` | [Generation](archive-documentation.log) and [check](archive-documentation-check.log) |
| Full suite after restoring the helper | Passed with recorded warnings | [Full suite](archive-suite.log) |

```powershell
# Set $f14Source to an isolated package source directory containing the updated files.
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F01/run_tests.R $f14Source '^(Archive_Completeness|Report_Timezone)$'
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F14/run_archive_mutations.R $f14Source
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F14/show_archive_completeness.R (Join-Path $f14Source 'R')
```
