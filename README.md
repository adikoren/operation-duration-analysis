# Operation Duration Analysis

An R script that reads a CSV of operations (start and end times), computes each operation's duration, and summarizes the durations per operation type: **Min, Max, Mean, Median**.

## Assignment

Given a CSV file with the columns `operationtype`, `starttime` and `endtime`, calculate for each operation type:

- **Min**: minimum operation duration
- **Max**: maximum operation duration
- **Mean**: average operation duration
- **Median**: median operation duration

Duration = `endtime - starttime`, in seconds.

## Requirements

- **R** (tested with R 4.6.2). Nothing else.
- Only **Base R** is used. No packages need to be installed, and no IDE is required.

## Files

| File | Purpose |
|---|---|
| `operations_analysis.R` | The analysis script |
| `tests.R` | Automated tests (Base R only) |
| `operations.csv` | The original assignment input (not modified by the tests) |
| `results.csv` | Output generated from `operations.csv` |
| `README.md` | This document |
| `.gitignore` | Ignores R session files, IDE metadata and macOS system files |

## How to run

Run these commands from the repository root:

```bash
Rscript operations_analysis.R operations.csv
```

Prints the results to the console and saves them to `results.csv` (the default output path).

```bash
Rscript operations_analysis.R operations.csv results.csv
```

Same, with an explicit output path. Any path works: relative paths are resolved against the current directory.

```bash
Rscript tests.R
```

Runs all automated tests and prints a summary. The exit status is `0` when all tests pass and `1` when any test fails.

### Output

Console output for the assignment input:

```
 operationtype Min Max  Mean Median
        delete   4   7 5.500    5.5
          find   2   5 3.667    4.0
        update   7   7 7.000    7.0

Results saved to: results.csv 
```

The console pads every column to the same number of decimals (R's normal formatting). The saved CSV contains the values themselves:

```
"operationtype","Min","Max","Mean","Median"
"delete",4,7,5.5,5.5
"find",2,5,3.667,4
"update",7,7,7,7
```

## Input format

- A CSV file with a header row and comma separators.
- Required columns: `operationtype`, `starttime`, `endtime`. Names are case-sensitive.
- Any additional columns are allowed and ignored.
- Timestamps may be integers or decimals, negative or positive. Rows may be in any order.
- Operation types are arbitrary text and are compared exactly (case-sensitive).
- The file must be **UTF-8** text. A UTF-8 byte-order mark (written by Excel) is accepted.
- Non-ASCII text such as Hebrew operation types is supported in any locale, and the output CSV is always UTF-8.

## Validation behavior

Invalid input stops the script with a clear message and a non-zero exit status. Nothing is silently dropped. Messages name the column and the data row numbers (1 = first row after the header).

| Check | Example error |
|---|---|
| File exists and is readable | `Input file not found: x.csv` |
| File is not empty | `Input file is empty` |
| File is valid UTF-8 text | `Input file is not valid UTF-8 text (line 3). Save the CSV file as UTF-8.` |
| No duplicate column names | `Duplicate column name(s) in CSV header: starttime` |
| Required columns present | `Missing required column(s): endtime. Found columns: ...` |
| At least one data row | `The CSV file has a header but no data rows.` |
| Every data row has the same number of fields as the header | `Wrong number of fields (the header has 3) at data row(s): 2` |
| No missing values (empty field or `NA`) in required columns | `Missing value in column 'endtime' at data row(s): 3` |
| Operation type not empty or whitespace-only (spaces, tabs, non-breaking and other Unicode spaces) | `Empty or whitespace-only operationtype at data row(s): 2` |
| Timestamps are numeric | `Non-numeric value in column 'starttime' ...` |
| Timestamps are finite (no `Inf`, `-Inf`, `NaN`) | `Non-finite value (Inf, -Inf or NaN) in column 'endtime' ...` |
| Durations are finite (no overflow) | `Non-finite duration ...` |
| `endtime` is not earlier than `starttime` | `endtime is earlier than starttime (negative duration) ...` |
| Output path is not the input file | `Output path is the same file as the input, which would overwrite the input data` |
| Output folder exists (checked before anything is printed) | `Output folder does not exist: reports` |
| Output path is a file, not a folder | `Output path is a folder, not a file: ...` |

Zero-duration operations (`endtime == starttime`) are valid. Negative timestamps are valid. The script does not restrict operation types to a fixed list.

## Design decisions

- **Functions with one responsibility each**: loading, validation, duration calculation, statistics, grouping, output and execution are separate functions, so each can be read, tested and changed alone.
- **Statistics as a list** (`STATISTICS`): the list names become the output column names. Column names are never hardcoded, so a new metric needs one line.
- **Base R aggregation**: `split()` groups the durations by operation type, `lapply()` computes the statistics per group, and `rbind()` / `data.frame()` build the result table.
- **Rounding after aggregation**: values are rounded to 3 decimals with `round()` only once, at the end. Durations are never rounded individually. Values stay numeric; they are never converted to strings.
- **Fail-fast validation**: each check stops at the first problem instead of dropping rows.
- **Input read as text, then converted**: `read.csv(colClasses = "character")` lets the script report exactly which value is not a valid number. `check.names = FALSE` keeps duplicate column names visible so they can be rejected.
- **Strict reading**: the file is read as raw UTF-8 lines first. Invalid bytes, and rows whose field count differs from the header, are errors with a row number. `read.csv()` warnings are turned into errors, so no row is ever dropped silently.
- **Locale independence**: the input is read through a UTF-8 text connection and the output is written as UTF-8 bytes. The results are the same under the C, UTF-8 and other locales (the test suite runs under both C and UTF-8).
- **Deterministic order**: operation types are sorted in byte order (`sort(..., method = "radix")`), so the row order is the same on every machine.
- **Main guard**: `operations_analysis.R` runs `main()` only when executed with `Rscript`. `tests.R` can `source()` it without side effects.

## Assumptions

- `starttime` and `endtime` are in seconds, so durations are in seconds.
- Operation types are matched exactly. `"find"` and `"Find"`, or `"find "` (with a trailing space), are different types.
- Rounding uses R's `round()`, so exact halves at the 4th decimal follow R's rounding rule.
- Results are sorted by operation type in byte order, so uppercase letters come before lowercase (`Delete` before `find`). This order does not depend on the locale.
- Median of an even number of values is the mean of the two middle values (R's `median()`).
- The whole file is read into memory. This is fine for a take-home-sized file; a very large file would need a different approach.

## Time and space complexity

Let `n` be the number of data rows, `c` the number of columns, `k` the number of distinct operation types, and `s` the number of statistics (here `s = 4`).

| Step | Time | Space |
|---|---|---|
| Load (read lines, `count.fields` check, `read.csv`) | O(n·c) | O(n·c) |
| Validation (each check is one linear pass) | O(n) | O(n) temporary logical vectors |
| Durations (vectorized subtraction) | O(n) | O(n) |
| Grouping (`split`, sorts the `k` distinct types) | O(n + k log k) | O(n) |
| Statistics: Min, Max, Mean per group | O(n) in total, O(n·s) for all statistics | O(k·s) for the result |
| Median per group (sorts each group) | O(m log m) per group; O(n log n) worst case over all groups (R uses partial sorting, so it is often closer to linear) | O(n) |
| Output (`rbind`, `data.frame`, `write.csv`) | O(k·s) | O(k·s) |

**Overall:** O(n·c + n log n) time in the worst case, and O(n·c) space. The median's sort is the only step that is not strictly linear.

## How to add a statistic

Add one line to `STATISTICS` in `operations_analysis.R`:

```r
STATISTICS <- list(
  Min = min,
  Max = max,
  Mean = mean,
  Median = median,
  Count = length   # new column, no other change needed
)
```

Any function that takes a numeric vector and returns one number works (for example `sd`). The new column appears in the console and in `results.csv` automatically. The tests include an example of a custom statistic (`test_custom_statistic_adds_a_column`).

## How to add a validation rule

1. Write a small function in the validation section of `operations_analysis.R`, for example:

   ```r
   check_no_zero_durations <- function(data) {
     durations <- calculate_durations(data)
     zero <- durations == 0
     if (any(zero)) {
       stop_on_rows("Zero-duration operation", which(zero))
     }
     invisible(TRUE)
   }
   ```

2. Call it from `validate_operations()`.
3. Add a test in `tests.R` and add it to the `tests` list. Use `expect_error_matching()` for invalid input.
