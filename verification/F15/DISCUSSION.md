# F-15 PurpleAir identifiers and analysis fields

## Sensor ID lengths

At `31e9f3c`, the monitor workbook reader accepted all-digit PurpleAir IDs with at least five digits. The archive and analysis readers matched exactly six digits in the filenames produced by the CSV writer. PurpleAir's guide describes sensor indexes as four to six characters, and its staff support example confirms a five-digit numeric index. [PurpleAir sensor index guide](https://community.purpleair.com/t/sensor-indexes-and-read-keys/4000) and [five-digit support example](https://community.purpleair.com/t/what-are-sensor-indexes-and-sensor-read-keys/7820/7).

An offline run used the actual CSV writer and readers from `31e9f3c` on a temporary workbook and daily and hourly archives for four synthetic IDs. The workbook accepted `12345`, `123456`, and `1234567`. The archive and analysis readers associated the files with `123456` only. For the other IDs, the instant report's archive data had missing keys and the analysis loader omitted their monitor metadata. The bundled example workbook contains eight PurpleAir entries, all with six-digit IDs. The run exited 0 on R 4.4.2 with locale startup warnings. [Example script](show_purpleair_ids.R) and [recorded output](purpleair-id-example.txt).

On 2026-12-11 the user approved applying the published four- to six-digit range to all existing PurpleAir ID checks and documenting it in the SOP. The corrected example recognizes all three valid IDs across the workbook, archive and analysis, and rejects the seven-digit ID in each. [Corrected output](purpleair-id-after.txt) and [resolution](RESOLUTION.md).

## PM2.5 analysis labels

The analysis loader puts PurpleAir's `pm2.5_alt` estimate into the shared `.value` field for plots and tables labeled “Calibrated.” The API returns ALT-CF3 by default. Its calibration factor was estimated by comparing PurpleAir readings with regulatory monitor readings. [PurpleAir API documentation](https://community.purpleair.com/t/what-is-the-difference-between-cf-1-atm-and-alt/6442) and [Wallace et al. (2021)](https://doi.org/10.1016/j.atmosenv.2021.118432).

The user approved keeping the label and asked for a note at the start of the calibrated PM2.5 statistics section that identifies the estimate and links to its source. [PM2.5 report template](../../inst/report-templates/Analysis_TemplatePM2_5.Rmd#L39).
