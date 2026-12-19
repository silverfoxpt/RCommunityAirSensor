# Formatting

On December 18, 2026, `lintr` 3.4.0 checked CoAirSensor 0.1.0 on Windows R 4.6.2 before and after the formatting pass. The runs used `lintr::lint_dir()` with caching disabled and the repository's `.lintr.R`. The baseline was `03c1111`. The checked formatting changes match `ee2f85b`. [VER-GEN-309](../verification/README.md#ver-gen-309) · [Linter configuration](../../.lintr.R)

## Findings by linter

| Linter | Baseline | Formatted |
| --- | ---: | ---: |
| `assignment_linter` | 4 | 4 |
| `brace_linter` | 57 | 11 |
| `commas_linter` | 23 | 0 |
| `indentation_linter` | 187 | 0 |
| `infix_spaces_linter` | 18 | 0 |
| `object_length_linter` | 59 | 59 |
| `object_name_linter` | 568 | 568 |
| `object_usage_linter` | 1,027 | 1,027 |
| `paren_body_linter` | 1 | 0 |
| `pipe_consistency_linter` | 577 | 577 |
| `pipe_continuation_linter` | 9 | 0 |
| `quotes_linter` | 17 | 17 |
| `return_linter` | 72 | 72 |
| `semicolon_linter` | 1 | 1 |
| `spaces_inside_linter` | 2 | 0 |
| `T_and_F_symbol_linter` | 8 | 8 |
| `trailing_blank_lines_linter` | 5 | 0 |
| `trailing_whitespace_linter` | 154 | 0 |
| **Total** | **2,789** | **2,344** |

## Source locations

The CSV records all 2,344 results from the formatted revision, comprising 1,317 style diagnostics and 1,027 warnings. Each row includes the repository-relative file, line, column, severity, linter, and diagnostic. [Lint findings CSV](lintr-findings.csv)

Nine object-usage warnings came from missing package exports in the analysis library. The warnings name `CoAirSensor` five times, `pkgnet` twice, and `devtools` and `usethis` once each. The CSV preserves the package names and replaces machine-specific library paths with a reference to the configured R library paths.
