# Session handoff

Saved: 2026-12-10 (America/New_York). The user stopped work for the day and requested this handoff. Resume only when the user returns; no further finding is being implemented now.

## Start here

1. Read repository `AGENT.md` and `TESTING_PROTOCOL.md`.
2. Read this file, [DECISION_LOG.md](DECISION_LOG.md), the current-status paragraphs in [FINDINGS.md](FINDINGS.md) and [VERIFICATION_REPORT.md](VERIFICATION_REPORT.md).
3. Inspect current Git status/history before editing. At handoff preparation, HEAD was `14153816daedbca2f228c15d69652997ccec3035` (`Fix F05`), branch dev, and the worktree was clean. The user committed the completed fixes. This handoff introduces documentation changes only; no agent commit was made.
4. Expected next discussion: **F-06**, unless the user steers elsewhere. Explain its discrepancy first, then await the user's decision before implementing.

## User workflow and scope

The original request was **step 1 of the 13-part protocol**, repository investigation. That step is complete. The user subsequently requested individual finding discussions: explain the discrepancy, let the user decide, implement an approved correction, and persist evidence. Record "need confirmation" or "decide later" only when the user chooses that disposition. An unresolved or unapproved item is simply awaiting a decision.

Minimal examples have helped the user understand discrepancies. Clearly distinguish source-level reasoning, executed examples, verified behavior and untested downstream effects. Report conflicts and uncertainty; do not silently select scientific thresholds or treat production code as the oracle. The current work does not authorize completion of the whole protocol or every remaining fix without these individual decisions.

## Completed decisions and evidence

| Finding | Approved behavior and completed change | Evidence |
| --- | --- | --- |
| F-01 | Use exact canonical workbook headings: `Data Sharing Setting`, `Location Short Code`, `Short Code`, `Host Contact Person`. Five mismatched references corrected. Three regressions pass; five mutations detected. | [F01/RESOLUTION.md](F01/RESOLUTION.md) |
| F-02 | Empty issue categories preserve the accumulated unresolved-monitor table. One-line return correction. Five cases / 11 assertions pass; two mutations detected. | [F02/RESOLUTION.md](F02/RESOLUTION.md) |
| F-03 | Failed PurpleAir daily/hourly requests leave the month incomplete, write no new completion entry and print a contextual console error. Preserve partial/error exports and allow retry. Necessary existing `dplyr::nrow` defect corrected to base `nrow`. Historical logs were not repaired. Five new cases / 41 assertions and the updated recorded fixture pass; four mutations detected. | [F03/RESOLUTION.md](F03/RESOLUTION.md) |
| F-04A | Add/pass downstream `records_folder`, defaulting to `Sys.getenv("RECORDS_ROOT_FOLDER")` when omitted. Preserve positional arguments. Reports keep public `records_root_folder`, forward it explicitly and no longer temporarily change the environment. Seven source files/seven Rd pages updated. Eight cases / 44 assertions pass; eight mutations detected. | [F04/RESOLUTION.md](F04/RESOLUTION.md) |
| F-16 | Remove unused private `.RExtEnvTest` reads from both downloader tests. Dummy keys, HTTP fixtures and assertions remain. Full suite changes from two setup errors to passing without private configuration. | [F16/RESOLUTION.md](F16/RESOLUTION.md) |
| F-05 | User chose Celsius after the offered Clarity Celsius alternative. Clarity measurements/archives remain Celsius; default spike cutoff is strictly above 60 degrees C, equivalent to 140 degrees F. Explicit thresholds documented in Celsius; graph labels corrected. Temperature plot limits follow data; other series retain existing bounds. Four cases / ten assertions pass; four mutations detected. | [F05/RESOLUTION.md](F05/RESOLUTION.md) |

F-05 applies to the Clarity path that was discussed. Do not infer approval to change PurpleAir's distinct provider/archive unit contract. This scope is recorded in the requirement and decision log.

Recent commits: `1415381` F-05; `26c4f52` F-16; `c023449` F-04A; `dcc6e16` F-03; `3a0a2a5` F-02; `923b0f7` F-01. Recheck history in the new session rather than assuming it has not moved.

## Pending work

**F-06 is next in numeric order:** Clarity supplies `relHumidInternal1HourMean.raw` to the malfunction helper, whose type detection searches for `humidity`. That name does not match, so it can use fallback 100 rather than the humidity default 101. This is a source-level discrepancy from the investigation, not yet an executed regression or an approved fix. Recheck current symbols/callers, explain with a small example if useful, and obtain the user's rule before changing it. See the F-06 row in [FINDINGS.md](FINDINGS.md); original line numbers may have shifted.

**F-04B remains awaiting a decision:** archive/upload-root propagation and Qualtrics snapshot roots still use `UPLOAD_ROOT_FOLDER` inconsistently with supplied paths. The user approved only records-folder propagation, then diverted to F-16 and F-05. No upload-root fix was authorized, and the user did not explicitly label it "decide later". Its scope is described at the end of [F04/RESOLUTION.md](F04/RESOLUTION.md).

F-07 through F-15 and F-17 through F-20 remain open. Their register is [FINDINGS.md](FINDINGS.md); details are in [SOURCE_WORKFLOWS.md](SOURCE_WORKFLOWS.md), [DOCUMENTATION_EVIDENCE.md](DOCUMENTATION_EVIDENCE.md), [TESTS_CONFIGURATION_DATA.md](TESTS_CONFIGURATION_DATA.md) and [EXTERNAL_INTERFACES.md](EXTERNAL_INTERFACES.md). Signed QAPP/controlling SOP approval and several scientific policies remain unspecified.

F-17 is especially relevant to testing: unqualified `months`, `days` and `cur_column` may rely on attachment/state. Some existing tests attach lubridate. A green aggregate suite does not resolve that namespace/runtime issue. `%||%` **is available in base R 4.4.2 on this machine**; do not repeat the earlier suspicion that it is missing here. Supported older R versions remain unsettled.

## Latest verification state

- Latest ordinary full suite passes: [F05/after-suite.log](F05/after-suite.log). It includes both recorded downloader workflows and the actual temperature template test, with no F-05 skip. No synthetic/private DCF or extra runner library attachment was needed.
- F-05 targeted before/after logs, mutation CSV/logs, documentation generation/check logs and SHA-256 file/restoration checks are in `F05/`. Generated Rd passes `tools::checkRd`.
- Existing R locale startup warnings and package-build-version warnings remain. R runs with locale C after failing to set C.UTF-8; several dependencies were built under R 4.4.3 while runtime is 4.4.2. F-05 documentation-generation log records session/dependency versions.
- F-01 through F-04A each have a successful isolated subset package build in their historical evidence. F-16/F-05 did not run a new build or full R CMD check. Full report/PDF rendering, installed-package template paths (F-18), scientific correctness repository-wide, and statement/branch coverage percentages have not been verified.
- Old F-01–F-04 logs correctly show the former F-16 blockers. Preserve them as historical evidence; current status is the later passing suite. Old F-03/F-04 fixture helpers that create synthetic DCF files are historical workarounds, unnecessary for current baseline runs.
- The traceability CSV currently has 3/5/6/8/2/4 mappings for F-01/F-02/F-03/F-04A/F-16/F-05. All six required protocol artifacts are maintained. Prior final checks found no broken relative Markdown links, diff whitespace errors or remaining temporary source mutations.

## Safe execution and useful commands

Workspace: `D:\R\RCommunityAirSensor`, PowerShell on Windows. R is not on PATH; use `C:\Program Files\R\R-4.4.2\bin\Rscript.exe` with **`--vanilla`**. Avoid private startup/environment files, real credentials, production workbooks, live sensor APIs, survey/email actions or production writes. The original human documents are evidence inputs; do not alter them.

Test a **fresh tracked-only temporary source copy**, not a stale installed package or a shared workspace with private configuration. Select tracked `DESCRIPTION`, `NAMESPACE`, `LICENSE`, `R`, `man`, `tests`, `inst` and **`data-raw`** paths with git ls-files; copy preserving relative paths. Include data-raw so the source-template regression actually executes. The former F-05 copy path and manifest are recorded in `F05/`, but temporary folders may disappear: recreate rather than relying on them. Do not reconstruct `.RExtEnvTest`.

```powershell
git -c safe.directory=D:/R/RCommunityAirSensor status --short
git -c safe.directory=D:/R/RCommunityAirSensor log -5 --oneline
# Set $nextSourceCopy to a fresh tracked-only source tree before running:
& 'C:\Program Files\R\R-4.4.2\bin\Rscript.exe' --vanilla verification/F01/run_tests.R $nextSourceCopy
& 'C:\Program Files\R\R-4.4.2\bin\Rscript.exe' --vanilla verification/F01/run_tests.R $nextSourceCopy '^Clarity_Temperature$'
```

The reusable runner clears known service credentials and operational roots in its child process. Retain output and actual `$LASTEXITCODE`. PowerShell may format R stderr warnings as NativeCommandError even when R exits 0; distinguish warnings from failures.

Before the next approved correction, run and record the current baseline; establish requirement/design first, demonstrate regression sensitivity, then implement and execute appropriate checks. Use isolated temporary mutations only, restore bytes and verify file hashes. Keep evidence in verification and preserve user changes. Apply the available code-review-and-quality skill when reviewing a fix; read its current instructions. Agent/delegation permissions must be taken from the new session's instructions, not inferred from old review records.

Use per-command `git -c safe.directory=D:/R/RCommunityAirSensor`; do not change global ownership configuration. Unsigned PowerShell script files were blocked by local execution policy; F-05 uses an R mutation driver instead, without altering system policy. Prefer R script files over complex inline native-command quoting for documentation generation. A native R build from a temporary working directory previously required sandbox escalation; request that through the tool only if a new necessary build requires it. Do not bypass permissions or launch operational helper/setup routines.

No work remains in flight. The next action after user resumption is discussion, not automatic implementation of F-06 or F-04B.
