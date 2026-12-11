# Finding decisions and resolution evidence

Started: 2026-12-10 (America/New_York).

The user requested that findings be discussed one at a time: explain the discrepancy, obtain the user's decision, implement the chosen correction, and record evidence; alternatively record "need confirmation" or "decide later" when the user selects that disposition. This authorizes follow-up investigation and decision tracking. A proposed correction is not an accepted decision.

The original step-1 investigation remains historical evidence. Follow-up changes and checks will be linked here and reflected in FINDINGS.md and VERIFICATION_REPORT.md. Each correction must retain independently justified expectations; execution evidence is required before marking behavior verified. Unrelated findings remain open.

## Discussion queue

| Finding | Discussion / decision status | Implementation and evidence |
| --- | --- | --- |
| F-01: workbook header capitalization | Resolved for approved canonical-header interface | Five references corrected; three regressions pass; five heading mutations detected; isolated build passes; full suite retains F-16 blockers |
| F-02: unresolved-monitor state erasure | Awaiting user decision | Explanation prepared below; no F-02 source changes |
| F-03 through F-20 | Not yet discussed | Open; see FINDINGS.md; F-16 baseline failure reproduced during F-01 verification |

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

At line 427, a category with no flagged rows returns NULL. Lines 441-447 assign each category's return value back into the accumulated list. Thus an empty later category can replace prior unresolved issues with NULL; the monthly report subsequently writes the consolidated result to `UnresolvedMonitor.csv` (`R/Qualtrics_Monthly_GenerateReport.R:225-231`). This remains a static F-02 finding; no F-02 workflow/regression has been executed.

Proposed rule: a category with no new issues leaves the accumulated unresolved list unchanged. Categories containing issues append them, preserving records already carried forward. This does not settle duplicate-issue or resolution-status policy.

User decision: **pending**. No F-02 correction is authorized by the F-01 heading decision, and none has been made.
