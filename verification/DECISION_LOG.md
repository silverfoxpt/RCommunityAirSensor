# Finding decisions and resolution evidence

Started: 2026-12-10 (America/New_York).

The user requested that findings be discussed one at a time: explain the discrepancy, obtain the user's decision, implement the chosen correction, and record evidence; alternatively record "need confirmation" or "decide later" when the user selects that disposition. This authorizes follow-up investigation and decision tracking. A proposed correction is not an accepted decision.

The original step-1 investigation remains historical evidence. Follow-up changes and checks will be linked here and reflected in FINDINGS.md and VERIFICATION_REPORT.md. Each correction must retain independently justified expectations; execution evidence is required before marking behavior verified. Unrelated findings remain open.

## Discussion queue

| Finding | Discussion / decision status | Implementation and evidence |
| --- | --- | --- |
| F-01: workbook header capitalization | Resolved for approved canonical-header interface | Five references corrected; three regressions pass; five heading mutations detected; isolated build passes; full suite retains F-16 blockers |
| F-02: unresolved-monitor state erasure | Resolved for approved preservation rule | One-line correction; five regression cases / 11 assertions pass; two mutations detected; example retains the issue; isolated build passes |
| F-03: partial PurpleAir downloads marked complete | Resolved for approved incomplete/no-completion-log/console-error rule | Five new cases pass; recorded fixture passes with synthetic setup; four mutations detected; build passes; prerequisite nrow defect fixed |
| F-04: explicit folder arguments not propagated | Awaiting user decision | Explanation prepared below; no F-04 code changes |
| F-05 through F-20 | Not yet discussed | Open; see FINDINGS.md; F-16 errors reproduced before/after F-01 through F-03 |

"Awaiting user decision" means no disposition has been selected. "Need confirmation" and "decide later" will be used only when the user chooses those states. An accepted correction may remain "verification pending" until relevant checks execute successfully; this is distinct from a resolved scientific specification.

## F-01: workbook header capitalization

Evidence: `setup_excel_file()` and `check_excel_file()` in `R/setupFolderStructure.R` define the same headings as the supplied workbook. Three Qualtrics readers ask for differently capitalized headings:

| Workbook/setup heading | Heading requested by a Qualtrics reader |
| --- | --- |
| Data Sharing Setting | Data sharing setting |
| Location Short Code | Location short code |
| Short Code | Short code |
| Host Contact Person | Host contact person |

Affected symbols: `read_monitor_info_from_monitor_tracking(type = "Qualtrics")` in `R/Helper_File.R`; `get_monitor_sites()` and `get_weekly_personnel_list()` in `R/Qualtrics_Helper_Secondary.R`. R column-name lookup is case-sensitive. A workbook matching setup/validation can therefore be incompatible with those readers. Monthly snapshots are copied without renaming their headings.

Decision: use the current workbook/setup headings as the canonical contract and correct these readers to match. No legacy aliases were requested.

User decision (2026-12-10): "Right, lets use the canonical workbooko heading (the full capitalized one)." Interpreted in the context of the four displayed headings: `Data Sharing Setting`, `Location Short Code`, `Short Code`, `Host Contact Person` (title case, not uppercase letters throughout).

Implementation: five incorrect header references replaced across `R/Helper_File.R` and `R/Qualtrics_Helper_Secondary.R`. No alias handling or workbook migration added. Three independent real-XLSX regression cases were added in `tests/testthat/test-Qualtrics_WorkbookHeaders.R`, covering the three readers and concrete device/site/contact association.

Evidence so far: [F01/baseline-suite.log](F01/baseline-suite.log) records the pre-change existing suite; its two downloader-file errors reproduce the separate F-16 private-config dependency. [F01/regression-before.log](F01/regression-before.log) records three missing-heading failures against original source. [F01/regression-after.log](F01/regression-after.log) records the same three cases passing after correction (R exit 0). [F01/after-suite.log](F01/after-suite.log) records the broader post-change suite, with the same two F-16 errors. No private configuration was copied or accessed by these runs.

Final result: all five individual heading reversions were detected by the expected regression, the isolated source was restored, and `R CMD build --no-build-vignettes --no-manual` passed. Independent five-axis code/test review found no blocking issue. Full evidence and commands: [F01/RESOLUTION.md](F01/RESOLUTION.md). F-01 is **resolved within the approved canonical-header interface**; broader live-survey correctness and legacy variants are not verified. Other findings remain undecided.

## F-02: unresolved-monitor state erasure

The consolidation helper is documented to append newly flagged issues to an existing unresolved-monitor list (`R/Qualtrics_Helper_Secondary.R`, `concentrate_unresolved_monitor_qualtrics`). It processes six categories: tracking, maintenance and data follow-up, separately for PurpleAir and Clarity.

Before correction, line 427 returned NULL for a category with no flagged rows. Lines 441-447 assigned each category's return value back into the accumulated list, so an empty later category could replace prior unresolved issues with NULL. The monthly report writes the consolidated result to `UnresolvedMonitor.csv` (`R/Qualtrics_Monthly_GenerateReport.R:225-231`). Initially identified statically, the in-memory symptom was reproduced before the decision: one tracking issue and no other issues returned NULL. See [F02/EXAMPLE.md](F02/EXAMPLE.md) and its original script/raw output. At that example stage no production fix or formal F-02 regression had been added. No monthly report or production CSV write has been executed for this finding.

Approved rule: a category with no new issues leaves the accumulated unresolved list unchanged. Categories containing issues append them, preserving records already carried forward. This does not settle duplicate-issue or resolution-status policy.

User decision (2026-12-10): "Ahh... okay, fix it to preserve the accumulated list". This separately authorizes the bounded F-02 correction and relevant verification.

Implementation: the empty-category branch returns `unresolvedList`. Five test blocks / 11 assertions verify exact prior-record/schema preservation and append behavior through all six categories. The original example now returns its one tracking record. Both isolated mutations are detected by behavioral assertions; fixed source restoration is hash-confirmed. The isolated package build passes. The broader suite retains the same two F-16 private-file errors, so no full-suite success is claimed. Independent code/test review found no blocking issue. F-02 is **resolved within the approved accumulation-preservation scope**. Evidence: [F02/RESOLUTION.md](F02/RESOLUTION.md).

## F-03: failed PurpleAir downloads can suppress retries

Before correction, `save_purpleAir_to_csv()` converted individual history-request errors to NULL using `purrr::possibly` (baseline `R/Download_PurpleAir.R:129-155`). `save_aq_to_csv()` wrote an error-message CSV for NULL (`R/Download_HelperPurpleAir.R:264-267`). The entry point nevertheless appended `COMPLETED` (baseline `:164-172`), and a later invocation exited when any log entry existed for that month (`:110-112`). This could suppress normal retry despite unsuccessful required requests.

Approved rule: failed requests prevent completion from being recorded, allowing a later retry; print a contextual error to the console. Preserve existing batch continuation/partial exports and retry the whole month when rerun. A genuinely successful empty-history acceptance policy remains separate: the current helper raises errors for empty histories, and its classification is unchanged.

User decision (2026-12-10): "Yep, leaving the month incomplete, and dont record the month as completed in the logs. Print out an error message to the console."

Implemented failure detection for daily and hourly requests, a contextual console summary, and return before completion append. Related F-03-A invalid `dplyr::nrow()` was reported and corrected to base nrow as a necessary prerequisite for prior-log/retry behavior. Five new cases / 41 assertions pass; the updated recorded fixture passes its two blocks / 23 assertions, retaining 16 exports and withholding completion. Four isolated mutations are detected and the build passes. The ordinary full suite retains two F-16 errors. Existing private config/namespace assumptions were accommodated only explicitly in temporary fixture execution, not fixed. Full evidence: [F03/RESOLUTION.md](F03/RESOLUTION.md). F-03 is **resolved within this approved scope**; no historical user log was modified.

## F-04: explicit folder arguments do not consistently reach readers

Downloads validate their supplied `records_folder`, but metadata helpers instead read `RECORDS_ROOT_FOLDER` from the environment. Instant reports handle records-root overrides but their archive loaders use `UPLOAD_ROOT_FOLDER` rather than the supplied output/archive root. Monthly Qualtrics concentration also uses helper-default roots. Baseline evidence and call-chain references are in FINDINGS.md / SOURCE_WORKFLOWS.md.

Example: a caller supplies records folder B while the environment points to A. Validation can check B, yet the actual metadata read comes from A. This can mix datasets or fail even though the supplied folder is valid.

Proposed rule: explicitly supplied folders govern downstream reads/writes; environment variables supply defaults only when arguments are omitted. User decision: **pending**. No F-04 correction has been made.
