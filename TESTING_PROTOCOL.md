# Scientific Software Testing and Verification Protocol

## Objective

Act as a senior software verification engineer with experience in scientific computing, environmental data processing, statistical analysis, and research software engineering.

Your task is to design, implement, execute, and critically evaluate a comprehensive test suite for this repository.

The objective is NOT simply to increase code coverage or demonstrate that the current implementation behaves consistently. The objective is to determine whether the implementation is logically, scientifically, and operationally correct.

Treat the existing implementation as potentially incorrect.

## 1. Repository investigation

Before implementing tests, investigate all relevant parts of the repository, including:

- Source code and exported functions.
- Package documentation and function specifications.
- README files and vignettes.
- Existing tests and test fixtures.
- Configuration files and environment variables.
- Database schemas and data structures.
- External API specifications.
- SOPs, QAPPs, and scientific references, where available (in /human_doc folder)
- Examples of actual input and output data.
- Downstream functions, packages, and applications.
- CI/CD configurations.
- Relevant Git history and documented design decisions.

Trace how data flows through the system, including across functions, files, modules, and packages.

Do not evaluate a function solely in isolation when its behavior depends on upstream assumptions or downstream requirements.

Identify contradictions between documentation, implementation, tests, and actual usage. Do not silently resolve these contradictions by assuming the implementation is correct.

## 2. Establish expected behavior independently

For each significant function or workflow, establish its intended behavior before deriving test expectations from its implementation.

Use the following sources of evidence:

1. Explicit requirements and approved project specifications.
2. Scientific and mathematical definitions.
3. SOPs, QAPPs, and relevant methodological references.
4. External API and data-format contracts.
5. Package documentation.
6. Upstream and downstream interface requirements.
7. Existing implementation, only as supporting evidence.

The existing implementation must not be treated as the sole authority for correctness.

Where practical, derive expected results from requirements and mathematical reasoning before inspecting the corresponding implementation body.

Classify each requirement as:

- Verified: supported by authoritative evidence.
- Inferred: supported by reasonable but indirect evidence.
- Ambiguous: multiple interpretations are plausible.
- Conflicting: available sources disagree.
- Unspecified: insufficient information exists.

Document assumptions and uncertainties explicitly. Do not invent scientific thresholds, business rules, or data-handling policies.

## 3. Establish traceability

Create and maintain a requirements traceability matrix.

Assign unique identifiers to requirements and test cases.

For each requirement, document:

- Requirement ID and description.
- Source of the requirement.
- Relevant repository file paths, symbols, and line numbers or section references.
- Relevant external references and their versions, where applicable.
- Functions and workflows implementing the requirement.
- Corresponding test case IDs and file locations.
- Scientific or operational importance.
- Confidence in the requirement.
- Verification status.

Trace both forward and backward:

- Every important requirement should map to one or more tests.
- Every test should map to a requirement, invariant, contract, or documented regression.

Identify untested requirements, undocumented behaviors, and tests without meaningful justification.

Use stable identifiers and function names in addition to line numbers, since line numbers may change over time.

## 4. Design logically independent tests

For every test, explicitly establish:

- What behavior is being tested?
- Why should that behavior be correct?
- What is the source of the expected result?
- Under what conditions should the test pass?
- What specific incorrect implementation should cause it to fail?

Use independent test oracles wherever possible:

- Manually calculated results.
- Analytically known solutions.
- Independently implemented reference calculations.
- Authoritative reference datasets.
- Mathematical invariants.
- External specifications.
- Previously verified regression cases.

Do not generate expected outputs by calling the function under test.

Do not calculate expected outputs using another production function that shares the same potentially incorrect implementation.

Do not copy the implementation's algorithm into the test merely to reproduce its output.

Do not automatically accept existing output as a golden reference.

If no reliable oracle exists, document the limitation and use appropriate property-based or metamorphic testing instead.

## 5. Test design and coverage

Evaluate the applicability of the following test categories for each component:

- Nominal behavior.
- Boundary conditions.
- Missing, malformed, and invalid inputs.
- Empty and degenerate datasets.
- Numerical precision and rounding.
- Statistical correctness.
- Data-type and schema validation.
- Mathematical and logical invariants.
- Error handling and failure recovery.
- Integration between functions and packages.
- Regression testing.
- Property-based testing.
- Metamorphic testing.
- Idempotency and reproducibility.
- External dependency failures.
- State consistency and unintended side effects.
- Concurrency, where applicable.

Prioritize tests according to the consequences of failure rather than the ease of implementation.

Do not create redundant tests solely to increase test counts or coverage percentages.

## 6. Air-quality-specific verification

Pay particular attention to the scientific and operational risks associated with environmental monitoring data.

Where applicable, investigate:

### Temporal correctness

Parse and process download timestamps in UTC. Apply a requested output timezone at the point of return or formatting, preserving the instant. Test the exact clock time and offset with known instants, including daylight saving transitions where applicable.

- UTC versus local time.
- Daylight saving time transitions.
- Timestamp parsing and conversion.
- Inclusive versus exclusive time boundaries.
- Hourly, daily, and monthly aggregation.
- Irregular sampling intervals.
- Missing observation periods.
- Duplicate and out-of-order observations.

### Measurement correctness

Preserve missing and unusual measurement values during download for downstream QA/QC. Validate required sensor identities and report structure at ingestion.

- Pollutant units and unit conversions.
- Sensor-specific measurement definitions.
- Missing values versus genuine zero measurements.
- Negative, implausible, and non-finite values.
- Calibration and correction equations.
- Quality-control flags.
- Sensor downtime and maintenance periods.

### Statistical correctness

- Means, medians, standard deviations, and percentiles.
- Sample versus population statistics.
- Minimum data-completeness requirements.
- Handling of missing values in denominators.
- Outlier and anomaly detection.
- Threshold comparison operators.
- Small sample sizes.
- Numerical tolerances.

### Data integrity

- Correct association between devices, stations, and observations.
- Preservation of measurement units and metadata.
- Prevention of accidental row duplication.
- Prevention of unintended data loss.
- Join cardinality.
- Schema changes.
- Consistency between raw, processed, archived, and reported datasets.

### Operational correctness

- API pagination.
- API rate limits and transient failures.
- Partial API responses.
- Database transaction failures.
- Interrupted workflows.
- Retry behavior.
- Repeated ingestion of existing observations.
- Partial file writes.
- Report-generation failures.
- Consistency across package boundaries.

Do not assume that physically unusual measurements are necessarily invalid. Their treatment must follow documented scientific and QA/QC policies.

## 7. Implement tests

Follow the repository's existing testing conventions unless there is a justified reason to change them.

For R packages, prefer the existing testthat infrastructure.

Tests should be:

- Deterministic.
- Reproducible.
- Readable.
- Independently executable where practical.
- Minimally dependent on implementation details.
- Isolated from production infrastructure.
- Explicit about their input data and expected results.

Use small, human-verifiable synthetic datasets when practical.

Mock external services at appropriate boundaries, but do not mock the actual scientific or business logic being verified.

Separate unit tests, integration tests, and tests requiring external infrastructure.

Do not access production credentials, modify production databases, upload production data, or initiate destructive external operations.

Do not add dependencies without documenting why they are necessary.

For every test, record its requirement ID, the behavior it verifies, the source of the expected result, and the incorrect behavior the test should catch. Label each test as black-box or white-box.

- **Black-box.** Devise the case from documented requirements and interface contracts without reading the relevant implementation.
- **White-box.** Use this label whenever implementation reading informs the choice of inputs, setup, or assertions. Derive the expected result independently from the requirements.

## 8. Critically evaluate the tests

After implementing each test group, review the tests themselves as potentially incorrect software.

Investigate whether:

- Assertions actually verify meaningful behavior.
- Expected values are independently justified.
- Test data distinguish correct from incorrect implementations.
- Fixtures accidentally conceal edge cases.
- Mocks create unrealistic assumptions.
- Numerical tolerances are excessively permissive.
- Tests reproduce implementation errors.
- Tests pass without executing the relevant logic.
- Tests depend on execution order or global state.
- Tests fail for irrelevant implementation changes.
- Test names accurately describe what is verified.

Do not assume a test is valid merely because it passes.

## 9. Adversarial and mutation testing

Evaluate whether the test suite detects plausible implementation defects.

For high-risk components, introduce temporary mutations in an isolated working copy, such as:

- Replacing addition with subtraction.
- Changing greater-than to greater-than-or-equal.
- Removing missing-value checks.
- Changing statistical denominators.
- Introducing incorrect unit conversions.
- Shifting time boundaries.
- Removing deduplication.
- Changing join types or join keys.
- Removing error handling.
- Returning incomplete results.
- Bypassing quality-control conditions.

Run the relevant tests against each mutation.

Record:

- Mutation ID.
- Modified file and function.
- Nature of the introduced defect.
- Expected detecting tests.
- Actual detecting tests.
- Whether the mutation survived.
- Whether the mutation is behaviorally equivalent.
- Necessary improvements to the test suite.

Distinguish assertion failures from infrastructure, compilation, or unrelated execution failures.

Restore all temporary mutations after testing and verify that the original production files remain unchanged.

Do not introduce mutations directly into a shared or production branch.

## 10. Handle discovered defects responsibly

If a test fails against the original implementation:

1. Independently verify the test expectation.
2. Determine whether the failure indicates a test defect, implementation defect, specification conflict, or environmental problem.
3. Identify the root cause where possible.
4. Document the relevant evidence and affected files.
5. Assess potential downstream consequences.

Do not weaken assertions, regenerate expected values, or remove tests simply to make the suite pass.

Do not silently modify production code to satisfy tests.

Production-code defects must be reported separately, with proposed corrections and regression tests.

When you identify a production-code defect, pause work on the suite and give the user the evidence, a concrete example, and the decision needed using the guidance in [What to explain when pausing](#what-to-explain-when-pausing). The user makes the final decision on how to fix it. Resume after the user decides how to proceed.

## 11. Execute and verify

Run the existing test suite before introducing changes and record the baseline.

After adding each test, run it and the relevant regression tests with a focused run. Run the full suite after adding all tests for the section.

After implementing tests:

- Execute the new and existing tests.
- Run relevant package checks.
- Evaluate statement and branch coverage where supported.
- Execute cross-package integration tests where feasible.
- Verify reproducibility in a clean environment where possible.
- Record skipped tests and their reasons.
- Record dependency versions and relevant environment details.

Report exact commands, execution results, and limitations.

Do not claim that a test passed unless it was actually executed successfully.

Do not equate high code coverage with correctness.

## 12. Required deliverables

Maintain the following persistent repository artifacts:

### verification/REQUIREMENTS.md

Document identified requirements, intended behavior, scientific assumptions, source references, conflicts, and unresolved questions.

### verification/TRACEABILITY.csv

Maintain the mapping between requirements, implementation files, test cases, evidence, and verification status.

### verification/TEST_DESIGN.md

Document test strategies, independent oracles, synthetic datasets, expected values, and their derivations.

### verification/FINDINGS.md

Document suspected implementation defects, specification discrepancies, invalid tests, operational risks, and proposed corrections.

### verification/MUTATION_REPORT.md

Document introduced defects, detecting tests, surviving mutations, and remaining test weaknesses.

### verification/VERIFICATION_REPORT.md

Summarize:

- Scope of verification.
- Baseline commit and environment.
- Tests implemented and executed.
- Test execution results.
- Requirement coverage.
- Code coverage.
- Mutation testing results.
- Discovered defects.
- Untested or unverifiable components.
- Unresolved assumptions.
- Remaining risks.
- Recommended next steps.

## 13. Execution workflow

The offline download section and the monthly Qualtrics findings review are complete for their recorded scope. The next suite is Weekly Qualtrics Survey, followed by instant report and analysis. Within each section, finish the unit tests for helper files and functions before adding integration tests for the main workflows. [Sequence decision](verification/DECISION_LOG.md#weekly-qualtrics-suite-next) · [Pending monthly verification](verification/SESSION_HANDOFF.md#monthly-verification-still-pending)

Before designing an integration case, check the standalone requirements in `human_doc/`. If the expected project behavior is missing, unclear, or conflicting, ask the user and wait for clarification before writing assertions or running the affected case. Record their decision in the requirements or decision log and cite it in the test plan. Use third-party documentation for the external API contract and mock responses. Record unresolved provider behavior as **Need reverify** in the relevant finding and report the limits of the offline test.

For Monthly Qualtrics Survey, pause before each integration case and wait for the user's go-ahead for that case. [Monthly procedures](test-plan/MONTHLY_QUALTRICS_SURVEY.md#order-and-pause-before-each-integration-test)

Pause and ask the user whenever instructions or expected behavior are vague or conflicting, or an issue cannot be resolved within the current instructions. Resume the affected work after clarification.

For each component:

1. Investigate requirements and dependencies.
2. Establish expected behavior.
3. Record the test design and traceability.
4. Implement tests.
5. Execute tests.
6. Evaluate test correctness.
7. Conduct targeted mutation testing.
8. Update verification documentation.

Preserve an auditable history of decisions.

Do not treat passing tests as the sole completion criterion. A component is considered verified only within the scope of documented requirements, independently justified expectations, and successfully executed verification procedures.

When evidence is insufficient, report uncertainty rather than manufacturing confidence.

### What to explain when pausing

Give the user the context and a concrete example before asking for approval or a decision. Include enough detail for them to understand the behavior and its consequences from the pause message itself.

- **Before a test.** Name the case and workflow entry point, the behavior it checks, and a representative input with the expected outcome. Describe each intercepted API or client call and what the mock will return, the scratch files the case will read or write, and the checks that determine whether it passed. State which part of the workflow the mock exercises and identify any important live behavior that still needs verification.
- **For an inconsistency or open requirement.** Explain what the requirement says or leaves unspecified, what the code or service actually did or documents, and why the difference matters. Show a small example with concrete inputs and outcomes. Distinguish observed evidence from hypothetical examples. Explain how the available choices affect the workflow, then ask the specific question and wait for the user’s decision.

For example, an HTTP 500 during a monthly survey send creates a concrete logging decision. With no May `SendSurvey` entry, a later run can retry. If the failed attempt gets a `SendSurvey` entry, the next run skips the May send. Present that difference before asking what to record. [Example decision](verification/DECISION_LOG.md#monthly-invitation-and-repeat-submissions)
