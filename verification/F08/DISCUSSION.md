# F-08 Qualtrics distribution host

Qualtrics documents that API request URLs use the account's datacenter, including the Create Distributions endpoint. The R helper's documentation says that `base_url` selects the host, and its default is `https://usf.az1.qualtrics.com`. The helper builds its POST URL from a literal USF address, so supplying another host has no effect. [Qualtrics API Quick Start](https://developer-docs.qualtrics.com/docs/public-api/instructions/quick-start/qualtrics-api-quick-start/#getting-your-api-url), [R help](../../man/distribute_qualtrics_survey.Rd) and [request construction](../../R/Qualtrics_Helper_Main.R#L279).

The weekly and monthly send functions and the weekly reminder all rely on the distribution default. They also use a mailing-list helper that calls list creation and contact addition with their USF defaults. Users who need another datacenter for the complete send workflow would need the same host passed through all three API operations. The setup helper can record `QUALTRICS_BASE_URL`, commonly as a hostname without a scheme. [Weekly survey](../../R/Qualtrics_Weekly_SendSurvey.R#L110), [monthly survey](../../R/Qualtrics_Monthly_SendSurvey.R#L98), [reminder](../../R/Qualtrics_Weekly_SendReminder.R#L135), [mailing-list helper](../../R/Qualtrics_Helper_Secondary.R#L473) and [setup](../../R/userSetupHelper.R#L107).

## Original offline reproduction

On 2026-12-11 (America/New_York), R 4.4.2 ran the distribution helper from a temporary copy at `b93c703`. The example supplied the month-period implementation used by the existing expiration calculation to reach the request code in isolation. It captured each request at the HTTP send boundary using synthetic IDs and a dummy token. The script exited 0 with the existing locale warnings.

| Call | Captured POST destination |
| --- | --- |
| Omit `base_url` and unset `QUALTRICS_BASE_URL` | `https://usf.az1.qualtrics.com/API/v3/distributions` |
| Pass `base_url = "https://ca1.qualtrics.com"` | `https://usf.az1.qualtrics.com/API/v3/distributions` |
| Set `QUALTRICS_BASE_URL=ca1.qualtrics.com` and omit the argument | `https://usf.az1.qualtrics.com/API/v3/distributions` |

The example verifies request construction. The caller and mailing-list behavior above was traced in source. [Example script](show_distribution_host.R) and [recorded output](example-run.txt).

```powershell
$f08Scratch = Join-Path ([System.IO.Path]::GetTempPath()) ('RCommunityAirSensor-F08-' + [guid]::NewGuid())
New-Item -ItemType Directory -Path $f08Scratch -ErrorAction Stop | Out-Null
Copy-Item -LiteralPath 'R/Qualtrics_Helper_Main.R' -Destination $f08Scratch -ErrorAction Stop
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F08/show_distribution_host.R (Join-Path $f08Scratch 'Qualtrics_Helper_Main.R')
```

## Decision

On 2026-12-11 the user approved using `base_url` for distribution and forwarding it through the downstream send calls. The existing USF address is the default. [Resolution](RESOLUTION.md).
