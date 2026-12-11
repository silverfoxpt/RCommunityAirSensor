# F-09 Setup can replace existing configuration

`setup_helper()` tells users they can restart setup safely and that files already created will be kept. It collects values from the current run in an initially empty vector, then writes that vector to the selected environment file with `writeLines()`. In normal mode the destination is the home `.Renviron`. In development mode it is `.RTestEnviron` in the working directory. Both modes use the same write. [Setup promise](../../R/userSetupHelper.R#L72), [variable collection](../../R/userSetupHelper.R#L85) and [environment file write](../../R/userSetupHelper.R#L181).

Opting into SMTP currently prompts for an API key alone. When email is enabled, the weekly and monthly reports use an explicit `smtp_sender` argument or read `SMTP_SENDER` by default. The monthly report then uses a placeholder if the sender is empty. An address in the original environment file can be lost during a setup rerun. [SMTP setup](../../R/userSetupHelper.R#L157), [weekly report](../../R/Qualtrics_Weekly_GenerateReport.R#L181) and [monthly report](../../R/Qualtrics_Monthly_GenerateReport.R#L192).

## Offline reproduction

On 2026-12-11 (America/New_York), R 4.4.2 ran the original setup from a temporary copy at `fcd621e`, in development mode against a synthetic `.RTestEnviron`. The example fed scripted answers, stubbed folder and workbook creation, and guarded the write to the temporary file. The run exited 0 with existing locale startup warnings.

The fixture contained a comment, an unrelated custom variable, a Clarity API key, an SMTP sender address and two folder paths. The scripted rerun skipped the sensor and Qualtrics sections, entered an SMTP key and changed the folder paths. The result held only the new key and paths. The original comment, custom variable, Clarity key and sender address disappeared. The SMTP prompts requested the API key and then moved on to the folder setup. [Example script](show_setup_file_write.R) and [recorded output](example-run.txt).

```powershell
$f09Scratch = Join-Path ([System.IO.Path]::GetTempPath()) ('RCommunityAirSensor-F09-' + [guid]::NewGuid())
New-Item -ItemType Directory -Path $f09Scratch -ErrorAction Stop | Out-Null
Copy-Item -LiteralPath 'R/userSetupHelper.R' -Destination $f09Scratch -ErrorAction Stop
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F09/show_setup_file_write.R (Join-Path $f09Scratch 'userSetupHelper.R')
```

## Decision

The user approved reading the existing settings, asking before replacing each changed value, and preserving declined, skipped and unrelated settings. The user also approved prompting for the sender address and explaining the mailing-system setup when SMTP is enabled. [Resolution](RESOLUTION.md).
