# Preserve accumulated unresolved-monitor records

Finding: F-02. Requirement: REQ-F02-001. Date: 2026-12-10.

The user approved: "Ahh... okay, fix it to preserve the accumulated list" after reviewing the minimal example. In `concentrate_unresolved_monitor_qualtrics()`, the empty-category branch at `R/Qualtrics_Helper_Secondary.R:427` now returns `unresolvedList` rather than NULL. Nonempty categories keep their existing append operation. Duplicate handling, resolution-status policy and downstream CSV/report behavior were not changed.

Baseline: branch `dev`, commit `923b0f70f57385a9c7757b0becafd0ae2bf08dae` (`Fixed F-01 problem`). The user's committed F-01 changes were preserved. Pre-existing working changes from the F-02 example were also preserved. No commit, reset, installation or production data operation was performed.

## Independent expectations and executed checks

The approved rule is an identity operation for a category without new issues. Existing dates, IDs, sites, reasons, statuses and empty-table schema must remain unchanged. Categories with issues retain the documented append contract. Tests use two synthetic provider rows, hand-specified expected records and a fixed 2026-04-15 clock, yielding literal new-record month `2026-04-01`. Only the upstream clock is stubbed; consolidation runs normally through the package.

New test file: `tests/testthat/test-Qualtrics_UnresolvedMonitor.R`, five test blocks, 11 assertions. Coverage includes all-clear categories; the original single-tracking-issue example; each of six categories individually with prior records; all six together; and zero observations with nonempty/empty incoming tables. Prior records deliberately include both `No` and `Yes` statuses to verify exact preservation, not to decide broader status policy.

| Execution | Result | Evidence |
| --- | --- | --- |
| Existing suite before F-02 source/test edits | R exit 1, same two F-16 ignored-private-file errors; nonblocked tests pass | [baseline-suite.log](baseline-suite.log) |
| New regressions before correction | 10 behavioral assertion failures; all-six positive control passes; testthat reports its 10-failure reporting limit | [regression-before.log](regression-before.log) |
| New regressions after correction, run alone | Five blocks / 11 assertions pass, R exit 0 | [regression-after.log](regression-after.log) |
| Original minimal example rerun | One EXAMPLE-1 / TrackingFail row retained; `is.null(result)` FALSE, R exit 0 | [minimal-example-after.log](minimal-example-after.log) |
| Broader suite after correction | Same two F-16 errors; F-01, F-02 and nonblocked existing tests pass | [after-suite.log](after-suite.log) |
| Reintroduce original empty return | TC-F02-001/002/003/005 detect the mutation by assertion failures | [M-F02-001.log](M-F02-001.log) |
| Replace accumulation with only newly added rows | TC-F02-003/004 detect dropped earlier records by assertion failures | [M-F02-002.log](M-F02-002.log) |
| Restored-source isolated package build | R CMD build exit 0; no vignette/manual generation | [build.log](build.log) |

The all-six case deliberately passes on the original implementation: it checks the existing nonempty append path, while the other cases distinguish the defect. In the final-category-only case before correction, the new record survives but prior records disappear; the expected table catches this partial loss as well as NULL results.

Both mutation variants were introduced separately only in an isolated temporary copy, then fixed source was restored in `finally`. Shared source hashes were unchanged during mutation testing, and restored copy hashes equal the intended fixed version ([RESTORATION_HASHES.txt](RESTORATION_HASHES.txt)). [MUTATIONS.csv](MUTATIONS.csv) lists anchors, changes and actual/expected detecting tests. These were assertion failures, not infrastructure or compilation failures. No mutation survived; no mutation remains in production source.

## Reproduction and limitations

Isolated source copy: `C:/Users/ACCOUNT_NOSYSADMIN2/AppData/Local/Temp/CoAirSensor-F02-1a2a7bb9b41441d595d9f359cb091b18`. It was created from 231 Git-tracked package paths (`DESCRIPTION`, `NAMESPACE`, `LICENSE`, `R/`, `man/`, `tests/`, `inst/`) before changes. Ignored private files were not copied. New tests and the changed source were copied in at the relevant phases. The existing [F01 test runner](../F01/run_tests.R) was reused; it loads the explicit source copy and unsets known service credentials/operational roots.

Exact test commands, run from the repository root with output/exit code captured to the phase-specific logs:

```powershell
$f02Copy = 'C:\Users\ACCOUN~2\AppData\Local\Temp\CoAirSensor-F02-1a2a7bb9b41441d595d9f359cb091b18'
& 'C:\Program Files\R\R-4.4.2\bin\Rscript.exe' --vanilla verification/F01/run_tests.R $f02Copy
& 'C:\Program Files\R\R-4.4.2\bin\Rscript.exe' --vanilla verification/F01/run_tests.R $f02Copy '^Qualtrics_UnresolvedMonitor$'
& 'C:\Program Files\R\R-4.4.2\bin\Rscript.exe' --vanilla verification/F02/minimal_example.R
```

The first command ran before and after changes. The second ran against new tests before and after correction and once per mutation. The third reran the unchanged example against fixed workspace source; its real clock produces `2026-12-01`, whereas deterministic tests use their fixed April clock.

Build command, from the restored isolated source directory, with `R_ENVIRON_USER`, `R_PROFILE_USER`, `R_ENVIRON` and `R_PROFILE` set to `NUL`:

```powershell
& 'C:\Program Files\R\R-4.4.2\bin\R.exe' CMD build --no-build-vignettes --no-manual .
```

The first build launch was blocked by sandbox access to the temporary working directory before R started; the required approved rerun succeeded. Its tarball stays in the temporary copy. This subset build does not verify full repository report/vignette assets. R 4.4.2 locale warnings and dependency-build-version warnings remain recorded.

The broader suite is not green: F-16 still prevents the downloader blocks from running. No private configuration, real monitor/personnel data, live API, email, monthly report, production CSV write or schema migration was used. No code/branch coverage percentage, full R CMD check, older-R compatibility or end-to-end live application result is claimed.

Independent review using `code-review-and-quality` examined tests first and then correctness, readability, architecture, security and performance. No blocking code/test issue, new dependency or orphaned code was found. Status: **resolved for the approved accumulation-preservation behavior on this runtime**. Other findings retain their own decision status.
