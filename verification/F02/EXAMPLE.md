# F-02 minimal reproduction

Date: 2026-12-10. The user requested this example before deciding on a correction. This document preserves the original before-fix behavior. The user subsequently approved preservation; correction/check results are in [RESOLUTION.md](RESOLUTION.md).

Input: one synthetic PurpleAir sensor, `EXAMPLE-1` at `Example site`, with `PATQuestion1 = "Needs follow-up (*)"` and all health/data/Clarity question fields set to `"No"`. Incoming unresolved list: empty tibble. All fields are synthetic. Clarity question columns are included because the same function evaluates a zero-row Clarity branch.

The documented contract (`concentrate_unresolved_monitor_qualtrics` roxygen/Rd) says new flagged issues are appended to the incoming list. That suggests one `EXAMPLE-1` / `TrackingFail` record for this input. The actual unmodified function returned `NULL`.

The call sequence visible in source explains the result: line 441 adds the tracking issue; line 442 processes an empty maintenance category, whose line-427 `return()` produces NULL, and overwrites the accumulated list; later empty categories also return NULL.

Command executed from the repository root:

```powershell
& 'C:\Program Files\R\R-4.4.2\bin\Rscript.exe' --vanilla verification/F02/minimal_example.R
```

Observed output:

```text
Input: one PurpleAir tracking issue, no other issues.
Actual function result:
NULL
is.null(result): TRUE
Rscript exit code: 0
```

The command completed successfully and reproduced the data-loss symptom; exit 0 does not mean the function's behavior is correct. Previously observed locale startup warnings are retained in [minimal-example.log](minimal-example.log). The script [minimal_example.R](minimal_example.R) parses current workspace source and evaluates only the named consolidation function in a local environment with magrittr's pipe. It does not redefine or mock the function, modify source, load private configuration, contact services, or execute the monthly report/CSV writer. It prints the result in memory. Monthly CSV consequences remain a source-level downstream inference, not an executed file-write demonstration.

At the time of this original example no production correction or formal regression test had been added. After the user's approval, the same script was rerun against corrected source: it retains one EXAMPLE-1 / TrackingFail record and reports `is.null(result): FALSE` ([minimal-example-after.log](minimal-example-after.log)). The original NULL output above remains unchanged as before-fix evidence.
