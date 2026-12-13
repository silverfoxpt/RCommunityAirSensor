# MQ-F03 Template question GET and PUT use different datacenters

**Status. Fixed and unit verified.** The user selected `https://usf.az1.qualtrics.com` as the default and requested reusable API evidence for weekly testing. [Decision](../DECISION_LOG.md#qualtrics-default-datacenter-and-weekly-test-evidence) · [Execution evidence](../TEST_SUITE/RESULTS.md#mq-f03-qualtrics-question-routing) · [Weekly API evidence](../EXTERNAL_INTERFACES.md#qualtrics-api-findings-for-weekly-testing)

Qualtrics directs clients to the organization's HTTPS datacenter. Its guide says requests using `X-API-TOKEN` may be proxied from a different datacenter, with a notice in the response metadata. [Qualtrics datacenter guidance](https://developer-docs.qualtrics.com/docs/public-api/instructions/base-url-and-datacenter-ids/)

Previously the question GET used USF while question POST and PUT defaulted to IAD. All three now default to USF. The monthly and weekly template updaters pass one `base_url` to the shared matrix helper, and the monthly updater also passes it to both unresolved-question updates. [Question helpers](../../R/Qualtrics_Helper_Main.R#L208) · [Monthly template updater](../../R/Qualtrics_Monthly_UpdateTemplateSurvey.R#L194) · [Weekly template updater](../../R/Qualtrics_Weekly_UpdateTemplateSurvey.R#L49)

The earlier MQ-I01 run passed with the documented proxy-success shape for an off-host token request and verified the workbook-to-question handoff offline. Live account routing and service acceptance remain unverified. [MQ-I01 run](../TEST_SUITE/monthly-qualtrics-mq-i01.log) · [API evidence](../EXTERNAL_INTERFACES.md#qualtrics-question-replay-for-mq-i01)

MQ-B02 reused the proxy-success replay for both checklist variants. The public-device checks passed in both runs. The replay's scope was local request construction, file routing and logging. [MQ-B02 run](../TEST_SUITE/monthly-qualtrics-mq-b02.log) · [MQ-B02 API evidence](../EXTERNAL_INTERFACES.md#qualtrics-checklist-replay-for-mq-b02)
