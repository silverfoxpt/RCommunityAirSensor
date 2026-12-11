# F-14 Completeness and expected hourly observations

## Archived completeness counts rows

The Clarity and PurpleAir instant reports supply the expected number of UTC hours in the archive month. The original helpers compared that number with the number of nonmissing rows for each field. SOP v4 discusses missing and duplicate timestamps and directs reviewers to check monthly completeness against MonitorTracking. The user approved counting distinct expected hours and recording the duplicate scenario as a synthetic edge case. [Resolution](RESOLUTION.md) and [documentation evidence](../DOCUMENTATION_EVIDENCE.md).

An offline run used four expected UTC hours from 20:00 to 23:00 on April 30. With observed times of 20:00, 21:00, 21:00 and 23:00, both helpers returned `Full` for timestamps and PM2.5. The missing hour was 22:00, so three of four expected hours had data. Replacing the duplicate with May 1 at 00:00 also returned `Full`. Adding a second duplicate yielded `Miss: -25.00 %`. The run used R 4.4.2 and source from `8f29371`, and exited 0 with locale startup warnings. [Example script](show_archive_completeness.R) and [recorded output](archive-completeness-example.txt).

The corrected helpers report `Miss: 25.00 %` in all three cases by counting the three covered hours out of four. [Corrected output](archive-completeness-after.txt).

## Recorded provider responses

The repository's April 2026 historical fixtures contained zero repeated datasource/timestamp pairs within individual responses, across 21,686 hourly Clarity rows and 4,631 hourly PurpleAir rows. They also contained zero out-of-month or off-hour timestamps. Combining the two hourly Clarity responses yielded zero repeats across 15,996 ordinary sensor rows and 2,845 repeated rows across 5,690 reference rows. Each reference timestamp appeared in both recorded reports. [Audit script](audit_recorded_hours.R) and [recorded output](recorded-hours-audit.txt).

The Clarity downloader combines organization reports before exporting reference data to `CSV/Clarity-Reference`. Instant-report archived completeness reads the separate `CSV/Clarity` sensor archive. The reference overlap is an observed merge case. The archived completeness example for ordinary monitors remains a synthetic case, and the recorded audit covers one month. The provider documentation specifies Clarity's UTC hourly aggregation and inclusive-start/exclusive-end history windows for PurpleAir. [Clarity downloader](../../R/Download_Clarity.R#L196), [instant archive reader](../../R/Helper_File.R#L365), [Clarity aggregation](https://help.clarity.io/knowledge/how-are-the-hourly-data-averaged-on-smart-city), and [PurpleAir historical requests](https://community.purpleair.com/t/loop-api-calls-for-historical-data/4623).

## Clarity month-end follow-up

The original finding noted that the recent-data check could omit the final expected hour. The F-13 change supplies the following midnight as the exclusive end. With 22:00 present and the following 23:00 missing, the current Clarity helper identified 23:00 as missing. [Current caller](../../R/Report_GenerateClarity.R#L104), [F-13 timezone resolution](../F13/RESOLUTION.md#choose-the-report-timezone), and [executed example](archive-completeness-example.txt).
