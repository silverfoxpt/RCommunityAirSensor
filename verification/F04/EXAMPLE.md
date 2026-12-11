# F-04 minimal records-folder example

Date: 2026-12-10. Source baseline: `dcc6e167de084e291c2ec392bc58cb00ceb3cf01`, including the user's committed F-03 fix. The user requested this example before deciding on F-04. This document preserves that original output; the user subsequently approved F-04A records-folder propagation, recorded in [RESOLUTION.md](RESOLUTION.md).

Two synthetic temporary workbooks use the canonical schema. Folder A contains public PurpleAir sensor 555001; folder B contains public sensor 555002. RECORDS_ROOT_FOLDER is set to A for this child process; the actual downloader is called with explicit records_folder B. Workbook B passes the real check_excel_file validation. The actual metadata reader nevertheless returns 555001 from A.

Command executed from the repository root:

```powershell
& 'C:\Program Files\R\R-4.4.2\bin\Rscript.exe' --vanilla verification/F04/minimal_example.R
```

Observed output (setup chatter and existing locale warnings omitted here; retained in the raw log):

```text
Environment RECORDS_ROOT_FOLDER: A (sensor 555001)
Explicit records_folder argument: B (sensor 555002)
Workbook B validates: TRUE
Actual sensor selected by downloader: 555001
Stopped before any API request or sensor export.
Rscript exit code: 0
```

Evidence: [minimal_example.R](minimal_example.R), [minimal-example.log](minimal-example.log). The script loads current production function definitions into a local environment. It uses production setup only to create synthetic schema/scaffolding; the two sensor identities and which folder is explicitly supplied are specified independently. Real folder/workbook validation and real metadata/reference readers execute. A local downloader alias wraps the metadata-call boundary, lets the actual reader execute, then intentionally stops before API/export setup. The stop is caught only for the exact demonstration marker. No getter is called, no real credentials/private configuration are accessed, and no production data or source is changed. Temporary workbooks/scaffolding are cleaned up on exit; verification artifacts persist.

The demonstrated cause is `save_purpleAir_to_csv()` validating its records_folder argument but calling `read_monitor_info_from_monitor_tracking("PurpleAir")` without passing it. The reader uses Sys.getenv("RECORDS_ROOT_FOLDER") at `R/Helper_File.R:76`; its reference reader does the same. This can silently select another valid workbook when explicit and environment paths differ.

After the user's approval and correction, the same example selects 555002 from explicit folder B ([minimal-example-after.log](minimal-example-after.log)). The original 555001 output above is retained as before-fix evidence. Records-folder propagation is now resolved within the tested scope; the separate archive/upload/Qualtrics root branch (F-04B) remains awaiting a decision. This example never executes sensor APIs or exports.
