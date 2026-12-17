# Operation Duration Analysis

An R script that reads a CSV file of operations, computes each operation's duration (`endtime - starttime`, in seconds), and summarizes the durations per operation type: **Min, Max, Mean, Median** (rounded to 3 decimals).

Requires R. No external packages are needed.

## Files

| File | Purpose |
|---|---|
| `operations_analysis.R` | The script: `load_data`, `validate_data`, `calculate`, `analyze_operations`, `main` |
| `tests.R` | Automated tests using `stopifnot()` |
| `operations.csv` | The assignment input |
| `results.csv` | The output generated from `operations.csv` |
| `.gitignore` | Ignores R session files, IDE files and macOS system files |

## How to run

From the repository root:

```bash
Rscript operations_analysis.R operations.csv
```

The script takes exactly one argument, the input CSV path. It prints the results to the console and saves them to `results.csv`. The script refuses to run when the input file is `results.csv`, because that is the output file.

## How to test

```bash
Rscript tests.R
```

The tests print one PASS or FAIL line per test and a summary. The exit status is `1` if any test fails.

## Input and output

**Input:** a CSV file with a header row and the columns `operationtype`, `starttime` and `endtime`. Extra columns are ignored. Timestamps can be integers or decimals, positive or negative.

**Output:** `results.csv`, with one row per operation type:

```csv
"operationtype","Min","Max","Mean","Median"
"delete",4,7,5.5,5.5
"find",2,5,3.667,4
"update",7,7,7,7
```

## Assumptions

- The input is a standard, well-formed CSV file: a header row, comma-separated values, and one value per field.
- `starttime` and `endtime` are in seconds, so the durations are in seconds.
- Operation types are compared exactly. For example, `find` and `Find` are different operation types.

## Validation

The script stops at the first problem and prints a clear message. It never drops rows silently.

- The input file exists.
- The required columns exist, and no column name is duplicated.
- The file contains at least one data row.
- The required columns have no missing values (empty fields, `NA` or `NaN`).
- No operation type is empty or contains only spaces.
- Timestamps are numeric and not `Inf`.
- Durations are finite and not negative.

Zero-duration operations and negative timestamps are valid.

## Design decisions

- **Five functions, one job each.** `load_data` reads the file, `validate_data` checks it, `calculate` computes the statistics for one group, `analyze_operations` groups and rounds the results, and `main` runs the steps in order.
- **Standard R tools.** `read.csv()`, `aggregate()`, `round()` and `write.csv()` do the work.
- **Statistics in one place.** `calculate()` returns a named vector. `aggregate()` calls it once per operation type, and its names become the output column names.
- **Rounding after aggregation.** `round(..., 3)` is applied to the statistics, not to the individual durations.
- **Fail-fast validation.** All checks are in `validate_data()`.
- **Main guard.** `main()` runs only when the script is executed with `Rscript`. When the script is loaded with `source()`, as `tests.R` does, the functions are defined but `main()` does not run.

## Extensibility

- **New operation types** need no code changes. Each distinct value in `operationtype` becomes its own row in the results.
- **Additional rows** need no code changes. The statistics are computed from all rows.

## How to add a statistic

Only `calculate()` changes. For example, to add a count:

```r
calculate <- function(durations) {
  c(Min = min(durations), Max = max(durations),
    Mean = mean(durations), Median = median(durations),
    Count = length(durations))   # new column "Count" in the output
}
```

The new column appears in the console output and in `results.csv` automatically.
