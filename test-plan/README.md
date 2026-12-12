# CoAirSensor test plans

These plans apply [TESTING_PROTOCOL sections 2–6](../TESTING_PROTOCOL.md#2-establish-expected-behavior-independently) to the suite reviewed at `3eb42ed`. Read the [test-fix results](../verification/TEST_SUITE/RESULTS.md) for the cases executed since planning and [lessons from fixing tests](TESTING_LESSONS.md) for guidance to apply to new cases.

| Scope | Prompt | Plan | Requirement and case mapping |
| --- | --- | --- | --- |
| Unit | [Unit test prompt](UNIT_TEST_PROMPT.md) | [Unit test plan](UNIT_TEST_PLAN.md) | [Unit traceability](UNIT_TRACEABILITY.csv) |
| Integration | [Integration test prompt](INTEGRATION_TEST_PROMPT.md) | [Integration test plan](INTEGRATION_TEST_PLAN.md) | [Integration traceability](INTEGRATION_TRACEABILITY.csv) |

The issues report has a [production code register](TESTING_ISSUES.md#production-code-findings) with regression cases and open decisions, and a [current test suite register](TESTING_ISSUES.md#current-test-suite-findings) with assertion, fixture and setup gaps. Keep the existing `REQ-F…` and `TC-F…` identifiers when using the [repository verification history](../verification/TRACEABILITY.csv).

Start with the time, file, and provider helper contracts, alongside the Clarity and PurpleAir workflow replays. Then work through archive QA and analysis, followed by Qualtrics, report rendering, and setup. A unit test checks one function with controlled inputs. An integration test checks that the real producing and consuming components agree on a request, file, data structure, or state transition. Use both where failure at the handoff would have a distinct consequence.

Keep the ordinary testthat entry point for the offline tests. Use the plan locations for focused runs and retain the existing test files as coverage during any later reorganization. For new unit cases, use one matching test file per production source. For integration cases, extend the file that already owns the workflow. New workflow files can use `test-Workflow_<name>.R` when a shorter name would collide with a unit file. Use the separately invoked installed-package check for a real PDF toolchain. [Test runner](../tests/testthat.R) · [Installed template evidence](../verification/F18/RESOLUTION.md)
