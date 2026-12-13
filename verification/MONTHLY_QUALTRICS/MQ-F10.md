# MQ-F10 Monthly retrieval deadline and the Multiple link

**Status. Closed by user decision.** The analyst can keep using the Multiple link. Scheduled retrieval ends at the deadline and keeps the latest submission available when it runs. Responses submitted afterward have no effect on the saved report inputs unless someone intervenes manually. [User decision](../DECISION_LOG.md#monthly-invitation-and-repeat-submissions)

The distribution request sets `surveyLink.expirationDate`. Qualtrics' mailer guide says Multiple Completes links disregard the expiry shown in the distribution history. The user confirmed that the workflow relies on the retrieval schedule for the deadline. [Distribution helper](../../R/Qualtrics_Helper_Main.R#L299) · [Qualtrics email invitations and expiration settings](https://www.qualtrics.com/support/survey-platform/distributions-module/email-distribution/emails-overview/)

MQ-I04 verified the requested link type offline. MQ-I06 verified retention of the latest submission from the retrieval fixture. The schedule is user-confirmed and has no execution result in these cases. [MQ-I06 results](../TEST_SUITE/RESULTS.md#monthly-qualtrics-response-retrieval)
