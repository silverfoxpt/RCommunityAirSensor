## Testing and scientific verification

All testing and verification tasks must follow `TESTING_PROTOCOL.md`.

Treat production implementations as potentially incorrect. Derive expected test behavior independently from documented requirements, scientific definitions, interface contracts, and mathematical reasoning.

Maintain the verification artifacts in `verification/` throughout the task.

Never modify test expectations to accommodate an incorrect implementation. Report production defects directly to the user.

Never claim successful verification without execution evidence. Distinguish verified behavior, inferred behavior, unresolved specifications, and untested behavior.

## SOP versioning

For each SOP revision, create a new numbered document in `human_doc/`. Update its revision number and date, and record a summary of the changes in the new document. Preserve the previous version.
