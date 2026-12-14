# MQ-F09 Qualtrics mailing-list distribution recipient fields

**Status. Need reverify.** Qualtrics' Create Distribution page says to include both `mailingListId` and `contactId`, then shows a mailing-list send with `mailingListId` and `directoryId`. Its schema describes `contactId` as a lookup ID for an individual recipient and lists `directoryId` without marking it required. [Create Distribution](https://developer-docs.qualtrics.com/docs/public-api/distributions/create-distribution/) · [Request schema](https://developer-docs.qualtrics.com/docs/public-api/distributions/schemas/createdistributionrequest/)

The user deferred the live check for their own review. [Live check needed](../FINDINGS.md#live-check-needed)

The monthly workflow adds the analyst to a new list in the configured directory. The distribution helper sends `recipients = list(mailingListId = mailingID)` to target the list. Whether Qualtrics requires the directory ID in that POST, or a contact lookup ID for a list with one analyst, remains unverified. [Monthly sender](../../R/Qualtrics_Monthly_SendSurvey.R#L105) · [Distribution request](../../R/Qualtrics_Helper_Main.R#L295)

For a live check, use a designated test directory, mailing list, survey, and inbox. Verify which recipient fields Qualtrics accepts for a whole-list send. Record the submitted fields, datacenter, HTTP response and request ID. The offline MQ-I04 replay can check the workflow's handling of a simulated acceptance and the mailing-list ID passed across calls. [MQ-I04 plan](../../test-plan/MONTHLY_QUALTRICS_SURVEY.md#mq-i04-distribute-the-logged-survey-to-the-analyst)
