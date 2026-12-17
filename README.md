# Operation Duration Analysis

An R script that reads a CSV of operations, computes each operation's duration (`endtime - starttime`, in seconds), and summarizes the durations per operation type: **Min, Max, Mean, Median** (rounded to 3 decimals).

Requirements: **R only**. The solution uses Base R, with no packages and no IDE.

## Files

| File | Purpose |
|---|---|
| `operations_analysis.R` | The script: five functions (`load_data`, `validate_data`, `calculate`, `analyze_operations`, `main`) |
| `tests.R` | 15 automated tests using `stopifnot()` |
| `operations.csv` | The original assignment input (only read, never changed) |
| `results.csv` | Output generated from `operations.csv` |
| `.gitignore` | Ignores R session files, IDE metadata and macOS files |

## How to run

From the repository root:

```bash
Rscript operations_analysis.R operations.csv
```

Prints the results to the console and saves them to `results.csv`. The script takes exactly one argument, the input CSV path. The output file is always `results.csv`.

The input file must not be `results.csv`. The script checks this with `normalizePath()` and stops with an error, so the input can never be overwritten.

## How to test

```bash
Rscript tests.R
```

Prints one PASS/FAIL line per test and a summary. The exit status is `1` if any test fails.

## Input and output

Input: a CSV with a header row and the columns `operationtype`, `starttime`, `endtime`. Extra columns are ignored. Timestamps can be integers or decimals, positive or negative.

Output (`results.csv`):

```
"operationtype","Min","Max","Mean","Median"
"delete",4,7,5.5,5.5
"find",2,5,3.667,4
"update",7,7,7,7
```

## Validation

The script stops with a clear message at the first problem. Nothing is silently dropped.

- Input file exists
- Required columns exist and no column name is duplicated
- The dataset has at least one data row
- No missing values (empty fields, `NA`, `NaN`) in the required columns
- No empty or blank operation types
- Timestamps are numeric and not `Inf`
- Durations are finite (no overflow) and not negative

Zero-duration operations and negative timestamps are valid.

## Assumptions

- The input is a standard, well-formed CSV: a header row, comma separators, one value per field, and UTF-8 or ASCII text. The script does not repair malformed files.
- `starttime` and `endtime` are in seconds.
- Operation types are compared exactly (`find` and `Find` are different types).
- The results are sorted by `aggregate()`, which uses the locale's sort order.
- The whole file is read into memory, which is fine for a take-home-sized file.

## Design decisions

- **Five small functions**, each with one job, so each can be explained and changed on its own.
- **`read.csv()` and `aggregate()`** do the reading and grouping. No custom parsing, serialization or locale handling.
- **`calculate()` returns a named vector** (Min, Max, Mean, Median). `aggregate()` calls it once per operation type, and the names become the output column names.
- **Rounding after aggregation**: `round(..., 3)` is applied to the statistics, never to individual durations.
- **Fail-fast validation** in one function, `validate_data()`, so all the rules are in one place.
- **Main guard**: `main()` runs only with `Rscript`, so `tests.R` can load the functions without running the program.

## How to add a statistic

Only `calculate()` changes. For example, to add a count:

```r
calculate <- function(durations) {
  c(Min = min(durations), Max = max(durations),
    Mean = mean(durations), Median = median(durations),
    Count = length(durations))   # new column "Count" in the output
}
```

The new column appears in the console and in `results.csv` automatically.

## Time and space complexity

Let `n` be the number of rows, `c` the number of columns, and `k` the number of operation types.

| Step | Time | Space |
|---|---|---|
| Read (`read.csv`) | O(n·c) | O(n·c) |
| Validation (linear checks) | O(n) | O(n) |
| Durations (vectorized subtraction) | O(n) | O(n) |
| Grouping (`aggregate` sorts the `k` types) | O(n + k log k) | O(n) |
| Min, Max, Mean per group | O(n) in total | O(k) |
| Median per group (sorts each group) | O(n log n) worst case | O(n) |

Overall: O(n·c + n log n) time and O(n·c) space. The median's sort is the only step that is not strictly linear.
