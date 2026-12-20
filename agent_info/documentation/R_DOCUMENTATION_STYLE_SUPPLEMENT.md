# Writing style supplement: natural technical prose

Read this file alongside `R_DOCUMENTATION_INSTRUCTIONS.md` before drafting or revising any public-facing package documentation. It adds stricter editorial requirements for prose, not new technical or package-build requirements.

The target style is Hung Nguyen's professional research and technical writing: concise, explanatory, and grounded in concrete observations. Write as someone familiar with the software explaining it to another researcher or developer. The reader should learn how the software behaves, why a choice matters, and how to use the result. Do not write as though issuing a series of instructions to another agent.

All examples in this guide are invented for editorial calibration. They do not establish facts about any actual package.

## 1. The primary rule: separate explanations from instructions

Use declarative, complete sentences as the default in README descriptions, conceptual articles, methods explanations, vignette narrative, and discussions of output. Name the entity that performs the action: the package, function, dataset, algorithm, analyst, or system.

An imperative is appropriate when the reader genuinely needs to perform an action. Installation commands, numbered procedures, configuration steps, and warnings that require immediate action can remain direct. Do not convert explanatory paragraphs into procedures simply because the subject is technical. Equally, do not turn a simple instruction into an awkward passive sentence.

**Avoid (an entire narrative written as commands):**

> Read the sensor observations. Group by hour. Calculate the mean. Preserve missing intervals. Inspect the output for gaps.

**Prefer (explanation of the same workflow):**

> The hourly aggregation calculates the mean of the observations recorded during each hour. Hours without observations remain in the output with missing values, allowing gaps in the time series to be identified.

If a user action follows, state it clearly: "Pass the hourly data to the plotting function." An article may alternate explanation and actual procedure without adopting one mode throughout.

Reject clipped phrases with implied subjects in narrative prose, including "Handles missing values.", "Supports multiple formats.", and "Returns a standardized result." Concise conventional labels, roxygen titles such as "Calculate hourly means", and compact argument or return-value descriptions remain appropriate where required by the reference format.

## 2. Write paragraphs, not disguised checklists

Develop a paragraph through its reasoning. A sentence introduces a concrete observation or mechanism; subsequent sentences add a related condition, explanation, consequence, or qualification. They should not merely enumerate additional features. Use lists when the reader needs to compare distinct options, follow an ordered procedure, or scan genuinely independent items.

Do not turn every paragraph into bullets headed by bold labels. Avoid headings for every small point, identical mini-sections, and obligatory sections called "Why this matters", "Key takeaways", "Benefits", or "Next steps" when the content does not justify them.

**Avoid:**

> **Input:** Accepts a data frame.
> **Processing:** Applies the specified threshold.
> **Output:** Generates a flagged data frame.
> **Benefit:** Enables efficient quality assurance.

**Prefer:**

> The screening function accepts a data frame of observations and applies the supplied threshold to the measured values. It returns the observations with a flag identifying records that exceed the threshold. The original measurements are retained for subsequent review.

Do not repeat that explanation in a concluding sentence, a feature list, and a callout. Keep the information where it helps the reader most.

## 3. Eliminate recurring grammatical templates

### 3.1 Artificially compressed sentences

Avoid strings of short, similarly structured sentences and unnecessary one-sentence paragraphs. Use longer sentences when conditions, dependencies, or comparisons belong together.

Avoid: "The function reads the file. The function checks the schema. The function returns an error."

Prefer: "The function checks the schema when it reads the file and returns an error if a required column is absent."

Do not join unrelated facts into a long sentence merely for variation. Use a natural mixture of short factual statements and developed explanations.

### 3.2 Participial tails and unearned causal implications

Watch for recurring sentence endings such as ", ensuring...", ", enabling...", ", providing...", ", allowing...", and ", making it easier to...". These constructions are grammatical and sometimes useful, but repeated use creates a predictable rhythm and can imply benefits that have not been established.

Avoid: "The function stores the raw records, ensuring data integrity while enabling seamless reproducibility."

Prefer: "The function stores the raw records separately from the processed data. The retained records can be used to reproduce the processing steps."

Remove the supposed benefit entirely when it is not supported. Never equate data retention with guaranteed integrity or reproducibility.

### 3.3 Noun-heavy prose and inflated verbs

Avoid unnecessary nominalizations (turning actions into abstract nouns) and strings of abstract process names. Prefer verbs that describe what actually occurs.

Avoid: "The implementation facilitates the automated identification and subsequent removal of duplicate observations."

Prefer: "The function identifies and removes duplicate observations."

Use technical nouns when they name established methods, objects, or concepts. For instance, "aggregation", "interpolation", and "calibration" need not be replaced for stylistic variety.

### 3.4 Manufactured contrasts and parallelism

Avoid habitual "not just X, but Y", "not only X but also Y", "rather than simply X", and "it's not about X; it's about Y" formulations. They often elevate an ordinary capability into a rhetorical claim.

Avoid: "The package does not just process sensor observations; it empowers researchers to unlock actionable insights."

Prefer: "The package processes sensor observations and produces summaries for analyst review."

Retain a substantive contrast when it explains a distinction that matters: "The flag identifies a potential anomaly; it does not establish that the observation is invalid."

Do not force attributes into groups of three or give them matching sentence shapes merely for rhetorical balance. A list should reflect the actual design and evidence.

### 3.5 Formulaic links and repetition

Do not begin each paragraph with "Additionally", "Furthermore", "Moreover", "Importantly", "In addition", or "Overall". These signals are useful when they express a real relationship, but cannot create cohesion by themselves.

Avoid repeating "This approach...", "This ensures...", "This allows...", "By doing so...", and "As a result..." after each factual sentence. Use a clear subject and name the mechanism where a consequence requires explanation.

Avoid: "The report contains the original timestamps. This allows for traceability. Furthermore, this ensures easier review."

Prefer: "The report retains the original timestamps so that analysts can locate the corresponding observations in the source data."

Keep a technically accurate term consistent instead of rotating through synonyms to sound varied.

## 4. Remove generic vocabulary and unsupported evaluations

Prefer concrete descriptions of inputs, operations, outputs, and conditions. Treat these words and phrases as editing triggers, not automatic indicators of poor writing:

| Pattern | Examples | Preferred treatment |
| --- | --- | --- |
| Promotional adjectives | seamless, powerful, robust, comprehensive, intuitive, cutting-edge | Identify the specific capability or measured property. Remove the adjective if no evidence supports it. |
| Inflated verbs | delve into, leverage, unlock, empower, facilitate, underscore | Prefer the actual operation: examine, use, calculate, compare, retain, or explain. |
| Empty significance claims | plays a crucial role, serves as a foundation, provides valuable insights, is essential for | Explain the concrete consequence, or omit the claim. |
| Spurious guarantees | ensures accuracy, guarantees reliability, eliminates errors | State what is checked, retained, rejected, or measured, including relevant limits. |
| Boilerplate openings | in today's data-driven landscape, in the context of, it is worth noting that | Begin with the relevant problem or fact. |
| Abstract benefits | streamline workflows, enhance data quality, support informed decision-making | Describe the work automated or the information available to the reader. |

Do not mechanically replace words. "Robust regression", "significant at the specified threshold", "feature", and other terms with domain-specific meanings remain appropriate. The problem is generic repetition or unsupported implication, not the presence of a particular word.

Never weaken necessary warnings, remove uncertainty, add a new claim, or change a scientific distinction to avoid a stylistic pattern.

## 5. Keep formatting and tone understated

Use sentence-case, informative headings. Prefer connected paragraphs in explanatory documents, with code blocks and figures placed where they support the narrative. Reserve bold text for genuine emphasis, labels required for navigation, or important distinctions that are difficult to see otherwise.

Avoid chat-response conventions in permanent documentation: canned greetings, unnecessary rhetorical questions, emojis, decorative dividers, sales-oriented taglines, repeated summaries of what the page will cover, and closing invitations to explore more. Use relevant navigation links instead.

Prefer commas, periods, or semicolons when they express the relationship clearly. Colons, parentheses, and em dashes are not prohibited, but avoid relying on repeated asides and punctuation-heavy sentences for rhythm. Do not remove correct technical punctuation indiscriminately.

Use "you" where direct guidance is appropriate, but do not begin every sentence with "You can...", "You should...", or "To do X...". Use "we" only when the authors are actually describing their choices or conducting a shared demonstration. Do not manufacture a personal voice, anecdotes, opinions, humor, deliberate errors, or colloquialisms.

## 6. Model the voice across a full passage

**Avoid (mechanical vignette prose):**

> ## Data ingestion
>
> Start by retrieving the observations. Ensure that the timestamps are standardized.
>
> ## Data cleaning
>
> Remove duplicate entries. Apply quality-control rules. Flag anomalous values.
>
> ## Report generation
>
> Generate a comprehensive report, enabling streamlined data analysis and ensuring robust decision-making.
>
> **Key takeaway:** This powerful workflow provides a seamless approach to data quality management.

**Prefer (when all stated behavior has been verified):**

> ## Preparing the observations for review
>
> Observations from different instruments may use different time zones. The ingestion stage converts timestamps to a common time zone before the records are combined. The original observation identifiers are retained, which makes it possible to locate records in the source data.
>
> The cleaning stage removes duplicate records and applies the configured screening rules to the remaining measurements. A record that triggers a screening rule is flagged rather than automatically discarded. This distinction is important when the measurements will be reviewed alongside information about instrument maintenance or local conditions.
>
> The report summarizes the flags and lists the records requiring review. It does not determine whether an individual measurement should be excluded from subsequent analysis.

In a working vignette, place verified code examples at the relevant points in this narrative. Do not reproduce this particular section or its scientific content unless the package actually behaves as described.

## 7. Mandatory final editorial pass

After technical verification, review each changed source document and its rendered prose, excluding code and literal identifiers from stylistic checks:

- Identify consecutive imperatives outside genuine procedures. Rewrite them as descriptive prose when they actually explain package behavior.
- Check for sentence fragments, repeated sentence openings, excessive participial tails, noun-heavy phrasing, formulaic contrasts, and generic claims. Resolve them according to the surrounding meaning.
- Merge unnecessary micro-sections, bold-label lists, and one-sentence paragraphs. Retain lists and headings that improve navigation, procedural clarity, or reference lookup.
- Test each paragraph for progression: does its next sentence explain something the reader did not already know?
- Check that examples, technical qualifications, numerical values, and source citations retain their meaning after editing.
- Read several paragraphs aloud, or inspect them as continuous text without Markdown formatting. Repair unnatural cadence without imposing a word-count target or artificially varying every sentence.

Do not apply automated word bans, fixed sentence-length quotas, punctuation quotas, or mechanical synonym substitutions. If searches or linting are used to locate likely patterns, treat their results as review candidates requiring context. Do not rewrite already clear prose to satisfy an artificial metric.

## 8. Basis for these instructions

These rules adapt empirical observations about LLM writing to the specific stylistic preferences of this project. In particular, Reinhart et al. found differences in grammatical and rhetorical patterns across human and model-generated text, including greater reliance on participial constructions and nominalizations in the instruction-tuned models examined. Studies of academic vocabulary also document shifts in the frequency of certain stylistic words. Neither establishes that an individual word or construction is uniquely attributable to AI.

The requirements concerning headings, imperatives, rhetorical contrasts, generic language, and paragraph organization are editorial preferences informed by technical-writing principles; they are not a claim that all models exhibit every listed pattern. Their purpose is readable, precise documentation, not to conceal authorship or classify text.

### Research

- Reinhart, A., et al. (2025). [Do LLMs write like humans? Variation in grammatical and rhetorical styles](https://pmc.ncbi.nlm.nih.gov/articles/PMC11874169/). Comparative corpus analysis of grammatical, lexical, and rhetorical features.
- Kobak, D., González-Márquez, R., Horvát, E.-Á., & Lause, J. (2025). [Delving into LLM-assisted writing in biomedical publications through excess vocabulary](https://doi.org/10.1126/sciadv.adt3813). *Science Advances*, 11(27), eadt3813. Large-scale study of changes in scientific abstract vocabulary.
- Juzek, T. S., & Ward, Z. B. (2025). [Why Does ChatGPT “Delve” So Much? Exploring the Sources of Lexical Overrepresentation in Large Language Models](https://aclanthology.org/2025.coling-main.426/). COLING 2025. Examines overrepresented vocabulary and possible explanations.

### Technical writing guidance

- [Diátaxis: Documentation modes](https://diataxis.fr/start-here/) — distinction between action-oriented documentation and explanation/reference.
- Google Developer Documentation Style Guide: [Voice and tone](https://developers.google.com/style/tone) and [Procedures](https://developers.google.com/style/procedures) — natural prose, varied sentence construction, and appropriate use of imperatives in procedural steps.
- Google Technical Writing: [Self-editing](https://developers.google.com/tech-writing/two/editing) — audience-appropriate revision and review.
