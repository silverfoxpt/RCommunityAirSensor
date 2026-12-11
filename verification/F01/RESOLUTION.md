# Use canonical headings in Qualtrics workbook readers

Date: 2026-12-10. Finding: F-01. Requirement: REQ-F01-001.

## Decision and change

The user chose the canonical workbook headings shown in the discussion: `Data Sharing Setting`, `Location Short Code`, `Short Code`, and `Host Contact Person`. This is title case as shown, not all-uppercase text. The workbook and its setup/check contract already use these spellings.

Five incorrect references on four source lines were corrected in three reader paths:

- `R/Helper_File.R:129`, `read_monitor_info_from_monitor_tracking(type = "Qualtrics")`: sharing heading.
- `R/Qualtrics_Helper_Secondary.R:71`, `get_weekly_personnel_list()`: host and short-code headings.
- `R/Qualtrics_Helper_Secondary.R:518,524`, `get_monitor_sites()`: location and sharing headings.

No legacy aliases, workbook migration, dependency, threshold, survey-operation or unrelated behavior change was introduced. Existing workbook data and tests were not edited. New regression coverage is in `tests/testthat/test-Qualtrics_WorkbookHeaders.R`.

## Independent verification design

Three testthat cases write real synthetic XLSX files with hand-specified canonical headings at row 2. Expected selected device/site/contact associations are literal examples justified by the approved schema and documented reader interfaces, not outputs from setup or another production function. Public, private and short-code rows distinguish correct selection and association. Only temporary roots are configured; no service request, real workbook/personnel data or private configuration is needed. See TEST_DESIGN.md for the complete data/oracle explanation.

## Executed results

| Execution | Result | Evidence |
| --- | --- | --- |
| Existing suite before source/test changes | R exit 1; two downloader-file errors at private `read.dcf` reads; other existing test blocks execute without failures | [baseline-suite.log](baseline-suite.log) |
| Three new regressions against original source | R exit 1; all three fail at missing canonical headings, establishing the reported defect | [regression-before.log](regression-before.log) |
| Same regressions after correction, run on their own | R exit 0; all three pass without relying on packages attached by other test files | [regression-after.log](regression-after.log) |
| Full suite after correction | R exit 1; same two pre-existing private-file errors; all three new cases and nonblocked existing cases pass | [after-suite.log](after-suite.log) |
| Five individual heading reversions in isolated source copy | Each produces the relevant missing-column error in the expected regression case; all five detected | [MUTATIONS.csv](MUTATIONS.csv), M-F01-001 through M-F01-005 logs |
| Restored-source package build | `R CMD build` exit 0, without vignette/manual generation, using the isolated source subset | [build.log](build.log) |
| Diff hygiene and copy restoration | `git diff --check` exit 0; isolated R/test source hashes equal current workspace versions after restoration | [RESTORATION_HASHES.txt](RESTORATION_HASHES.txt); final checks in EXECUTION_LOG.md |

Full-suite errors are F-16, independently present before this fix: both downloader test files unconditionally read an ignored `.RExtEnvTest` file. That separate finding remains open; no private file was supplied and no expectation was weakened to make the suite pass. These file-level errors prevent the five downloader `test_that` blocks from running. This is not a green full suite or a live Qualtrics verification.

Mutation failures are behavior-level missing-column errors reached through the readers, not compilation, environment or unrelated failures. Mutations were made only in the isolated temporary copy, restored in `finally`, and shared-workspace source hashes were checked unchanged during that experiment. The original before-fix implementation is preserved by the Git baseline; the workspace retains the intentional approved fix.

R 4.4.2 emitted the previously observed four C.UTF-8 locale warnings; several installed testing dependencies warn they were built under R 4.4.3. These warnings are visible in the logs. No dependency was installed or updated. No statement/branch coverage percentage, full `R CMD check`, native report rendering, live survey workflow or older-R compatibility result is claimed.

## Commands and isolation

Working source copy used:

```text
C:/Users/ACCOUNT_NOSYSADMIN2/AppData/Local/Temp/CoAirSensor-F01-afe1b922205f4ad297147d94fb8efa3b
```

Before any source/test edit, PowerShell created a uniquely named temporary directory and copied only Git-tracked `DESCRIPTION`, `NAMESPACE`, `LICENSE`, `R/`, `man/`, `tests/`, and `inst/` paths from the workspace. Ignored private files were excluded by construction. Later, only the new test and two changed R files were copied in at their respective phases. The installed CoAirSensor copy was not used as the function under test. `run_tests.R` calls `testthat::test_local` against the explicit source path and clears known service credentials and operational-root environment variables.

Exact test invocations, with PowerShell output capture to the corresponding log and `$LASTEXITCODE` appended:

```powershell
$f01Copy = 'C:\Users\ACCOUN~2\AppData\Local\Temp\CoAirSensor-F01-afe1b922205f4ad297147d94fb8efa3b'
& 'C:\Program Files\R\R-4.4.2\bin\Rscript.exe' --vanilla verification/F01/run_tests.R $f01Copy
& 'C:\Program Files\R\R-4.4.2\bin\Rscript.exe' --vanilla verification/F01/run_tests.R $f01Copy '^Qualtrics_WorkbookHeaders$'
```

The first invocation ran before and after changes; the second ran with the new tests before and after the source correction. Each mutation restored the fixed two R files from the workspace, replaced only the listed heading at its anchored line, ran the second invocation, and restored fixed copies in `finally`. MUTATIONS.csv provides exact file/line/wrong-heading/expected-case parameters for reproducing each variant.

Build command (temporary parent as working directory, `R_ENVIRON_USER`, `R_PROFILE_USER`, `R_ENVIRON`, and `R_PROFILE` set to `NUL` to suppress startup files):

```powershell
& 'C:\Program Files\R\R-4.4.2\bin\R.exe' CMD build --no-build-vignettes --no-manual $f01Copy
```

The first build launch was blocked by sandbox access to that working directory before R started. It was rerun with the required approval and succeeded; this is an execution-environment event, not a package failure. The tarball was written in the temporary parent. The build covers the isolated source subset; repository-relative report assets and the full vignette/release build remain outside this correction.

## Review and status

An independent agent reviewed tests first and then the five-reference source diff using the `code-review-and-quality` skill. Correctness, readability, architecture, security and performance review found no blocking issue, new runtime path, unnecessary abstraction/dependency or orphaned code. Its documentation-update note was addressed. Final execution evidence includes the broader suite, individual mutation checks and package build above.

Status: **F-01 resolved for the approved canonical-header interface on this runtime**. Historical capitalization variants are outside the approved contract; end-to-end live survey behavior is not established. Other findings remain open for their own decisions.
