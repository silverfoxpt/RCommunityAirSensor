# Record approved anomaly rules in SOP revision 4

On 2026-12-11 (America/New_York), the user approved at least 95% of all readings for trend dominance, the existing 12-hour flat-run rule, and µg/m³ for the 100 PM2.5 spike cutoff. The revised SOP records these rules in both the PurpleAir and Clarity sections. [SOP revision 4](<../../human_doc/F1c_SOP-MonthlyAirSensorDataCheck - v4 Full Automation.docx>).

- **Trend dominance.** Compare each reading with its predecessor. Flag a consistent direction when it accounts for at least 95% of all readings. The first reading and comparisons involving missing values contribute zero.
- **Prolonged runs.** Flag runs of repeated values, zeros or missing values that span strictly more than 12 elapsed hours. This automated check covers PM2.5 and temperature, plus NO2 for Clarity. The existing instructions for reviewing humidity remain in the SOP.
- **PM2.5 spikes.** Flag values strictly greater than 100 µg/m³.

The v4 header is dated December 11, 2026, and the front-page change record summarizes all three corrections. The main agent instructions now require a new numbered SOP copy, revision date and summary, and preservation of the prior version. [AGENT.md](../../AGENT.md).

## Verification

- Compared the package contents with v3. Only the body and header XML changed. The body changes are confined to the two revision-record paragraphs and six rule paragraphs. Both spike thresholds retain the superscript formatting for cubic meters.
- Confirmed that both Word files can be read with `officer::read_docx()`. Each yielded 134 rows in the programmatic document summary and the same metadata namespace warning. [DOCX check output](sop-v4-check.txt).
- The approved text matches both helpers' behavior in the synthetic trend, duration and spike examples. [Offline example](example-run.txt).
