# MQ-F03 Template question GET and PUT use different datacenters

Qualtrics directs clients to the organization's HTTPS datacenter. Its guide says requests using `X-API-TOKEN` may be proxied from a different datacenter, with a notice in the response metadata. [Qualtrics datacenter guidance](https://developer-docs.qualtrics.com/docs/public-api/instructions/base-url-and-datacenter-ids/)

The monthly template updater relies on the helper defaults. The question GET defaults to `usf.az1.qualtrics.com` and the PUT defaults to `iad1.qualtrics.com`. The approved F-08 host decision applies to mailing-list creation, contacts, and distribution. [Question GET](../../R/Qualtrics_Helper_Main.R#L208) · [Question PUT](../../R/Qualtrics_Helper_Main.R#L368) · [F-08 decision](../F08/RESOLUTION.md)

MQ-I01 passed with the documented proxy-success shape for an off-host token request and verified the workbook-to-question handoff offline. Account routing and actual service acceptance remain unverified. Confirm the intended template datacenter before changing host propagation. [MQ-I01 run](../TEST_SUITE/monthly-qualtrics-mq-i01.log) · [API evidence](../EXTERNAL_INTERFACES.md#qualtrics-question-replay-for-mq-i01)

MQ-B02 reused the proxy-success replay for both checklist variants. The public-device checks passed in both runs. The replay's scope was local request construction, file routing and logging. [MQ-B02 run](../TEST_SUITE/monthly-qualtrics-mq-b02.log) · [MQ-B02 API evidence](../EXTERNAL_INTERFACES.md#qualtrics-checklist-replay-for-mq-b02)
