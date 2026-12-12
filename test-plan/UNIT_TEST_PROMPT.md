# Prompt for unit tests

You are working on CoAirSensor, an R package that uses testthat edition 3. Write focused unit tests for small helper functions when implementation is authorized. For planning tasks, record the cases, independent expectations, and traceability without writing test code.

**One source file = one unit test file.** For `R/Helper_Time.R`, use `tests/testthat/test-Helper_Time.R`. Put all relevant helpers from that source file in the matching test file. Write multiple `test_that()` blocks for a function as needed. Preserve the requirement IDs and behaviors of existing regressions. Check the [unit test plan](UNIT_TEST_PLAN.md) for cases currently living in differently named files and the [integration prompt](INTEGRATION_TEST_PROMPT.md) for tests that exercise several components together.

## Testing goals

1. **Isolated.** Run each case independently with small inputs, temporary files, and scoped state. Use `withr::local_tempdir()` or `withr::local_tempfile()` for file operations. Read fixtures via `testthat::test_path()` and write only to test-owned temporary paths. Use synthetic credentials and substitute the API or database boundary. Keep the helper under test real.
2. **Repeatable.** Fix dates, times, time zones, seeds, paths, options, and environment variables the behavior depends on. Use `withr::local_envvar()`, `withr::local_options()`, and related helpers to restore state. Use injected functions, `testthat::local_mocked_bindings()`, or `mockery::stub()` as appropriate. Keep setup and cleanup local to each `test_that()` or its fixture helper.
3. **Self-checking.** Use `expect_*()` to assert behavior, including return values, classes, names, preserved state, and documented conditions. Check exact values or sets when size and membership matter. Use a justified tolerance for floating-point comparisons and `expect_snapshot_file()` when a stable file format warrants a snapshot. The test determines its own pass or fail.
4. **Timely.** Use the smallest data that distinguish correct behavior from a plausible error. Check the observable contract and avoid incidental call order or implementation details. When a helper mixes responsibilities, cover the usable contract and record a possible small refactor for later review.

## Cases by helper type

- **API helpers.** Use small hand-authored provider responses, existing sanitized fixtures, or injected transport. Check request URL, method, headers, body and response handling. Cover success, empty response, malformed response, failed status or transport, and secret-free diagnostics. Use dummy values for keys and addresses. Keep HTTP and client calls local to the mock.
- **File helpers.** Check paths, schemas, file contents, overwrite and preservation behavior as applicable. For an expected missing-file error, create the file in the temporary root, remove it immediately before the call, and assert the documented outcome. Include missing directories, absent columns and malformed files where they affect the contract.
- **Data and scientific helpers.** Create small tibbles or data frames in the case. Exercise empty inputs, missing columns, `NA`, zero, unexpected types and boundary values where relevant. Verify dates and time zones as exact instants. Use hand calculations for counts and statistics. Preserve provider-specific units and distinguish invalid or unspecified observations from documented exclusions.

Use the [lessons from fixing tests](TESTING_LESSONS.md) when selecting assertions and designing fixtures.

## Workflow

1. Inspect the source file and identify each relevant function, its callers and its external state. For each, record nominal behavior, edge cases, errors and warnings, and side effects.
2. Establish expected results from [TESTING_PROTOCOL sections 2–6](../TESTING_PROTOCOL.md#2-establish-expected-behavior-independently), the [project requirements](../verification/REQUIREMENTS.md), independent definitions, the SOP, and documented interfaces. Assign each requirement an authority classification of **Verified**, **Inferred**, **Ambiguous**, **Conflicting**, or **Unspecified**. Record conflicts and pending policies in the plan.
3. Map case and requirement IDs in the [unit traceability matrix](UNIT_TRACEABILITY.csv). State why each expected value is correct and what plausible incorrect behavior would fail the case. Use literal fixtures, hand calculations, invariants, or verified regressions as the oracle. Keep the expected result independent of package helpers that share the calculation under test.
4. When authorized, add focused `test_that()` blocks to the single matching test file. Use behavior-based names, make the requirement ID easy to find, and add comments when the expected result or mock needs explanation. Prefer ordinary readable testthat syntax and minimal fixtures and mocks.
5. When authorized to run the tests, run the focused file in a fresh R session and run the ordinary testthat suite. Record commands, versions, outcomes and limitations. Report discrepancies and keep the asserted behavior anchored to the documented oracle.
