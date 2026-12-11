# Mutation testing status

Initial step-1 status: no mutation testing was performed during repository investigation. The user subsequently approved the F-01 correction. Targeted mutation experiments for that correction are recorded below; this is not a project-wide mutation score.

## F-01: canonical-heading sensitivity

Requirement: REQ-F01-001. Source/test baseline: `5a68792acb9af319679542cc443aa478f2139d5b` plus the approved F-01 correction and new canonical-header regressions. Tests use the user-approved headings and hand-specified expected associations.

All mutations were performed separately in an isolated temporary package copy. Before each mutation, fixed source files were copied from the workspace. In `finally`, fixed copies were restored. Workspace source hashes before/after the experiment were identical, and restored copy hashes matched the workspace.

| Mutation | File / symbol / wrong heading | Expected detecting test | Actual detecting test | Outcome |
| --- | --- | --- | --- | --- |
| M-F01-001 | `R/Helper_File.R:129`, Qualtrics metadata branch: `Data sharing setting` | TC-F01-001 | TC-F01-001 | Detected; R exit 1, missing-column reader error |
| M-F01-002 | `R/Qualtrics_Helper_Secondary.R:71`, personnel: `Host contact person` | TC-F01-003 | TC-F01-003 | Detected; R exit 1, missing-column reader error |
| M-F01-003 | Same file/line, personnel: `Short code` | TC-F01-003 | TC-F01-003 | Detected; R exit 1, missing-column reader error |
| M-F01-004 | Same file `:518`, monitor sites: `Location short code` | TC-F01-002 | TC-F01-002 | Detected; R exit 1, missing-column reader error |
| M-F01-005 | Same file `:524`, monitor sites: `Data sharing setting` | TC-F01-002 | TC-F01-002 | Detected; R exit 1, missing-column reader error |

No survivor or behaviorally equivalent mutation was observed in these five targeted experiments. No test improvement was required for these heading reversions. This does not establish sensitivity to other scientific, state-management, or interface defects.

Evidence: [F01/MUTATIONS.csv](F01/MUTATIONS.csv), individual logs under `F01/`, and [F01/RESOLUTION.md](F01/RESOLUTION.md). Unmutated canonical regressions passed before the mutation experiments. Restored source then built successfully; no production mutation remains in the shared workspace.
