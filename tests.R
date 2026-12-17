# tests.R - automated tests (Base R only).
# Run from the repository root:  Rscript tests.R

source("operations_analysis.R")  # loads the functions; main() does not run

# Helper: checks that code() fails with an error message that matches pattern.
expect_error <- function(code, pattern) {
  message <- tryCatch({ code(); "(no error)" }, error = function(e) conditionMessage(e))
  stopifnot(message != "(no error)", grepl(pattern, message))
}

# Helper: writes CSV lines to a temporary file, then loads and validates it.
# The temporary file is deleted afterwards.
check_csv_lines <- function(lines) {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  writeLines(lines, path)
  validate_data(load_data(path))
}

# Runs one test. A failed stopifnot() or any error marks the test as FAIL.
run_test <- function(name, code) {
  result <- tryCatch({ code; "PASS" }, error = function(e) paste("FAIL:", conditionMessage(e)))
  cat(sprintf("%-60s %s\n", name, result))
  result == "PASS"
}

example <- read.csv("operations.csv", stringsAsFactors = FALSE)  # read only, never written
expected_example <- data.frame(
  operationtype = c("delete", "find", "update"),
  Min = c(4, 2, 7), Max = c(7, 5, 7), Mean = c(5.5, 3.667, 7), Median = c(5.5, 4, 7),
  stringsAsFactors = FALSE
)

results <- c(
  run_test("1. calculate() returns Min, Max, Mean and Median", {
    stopifnot(all.equal(calculate(c(4, 5, 2)), c(Min = 2, Max = 5, Mean = 11 / 3, Median = 4)))
  }),
  run_test("2. median of an even count is the mean of the two middle values", {
    stopifnot(calculate(c(1, 2, 3, 10))[["Median"]] == 2.5)
  }),
  run_test("3. zero and identical durations", {
    stopifnot(all.equal(calculate(c(0, 0)), c(Min = 0, Max = 0, Mean = 0, Median = 0)))
    stopifnot(all.equal(calculate(c(4, 4, 4)), c(Min = 4, Max = 4, Mean = 4, Median = 4)))
  }),
  run_test("4. original assignment example gives the expected table", {
    stopifnot(all.equal(analyze_operations(example), expected_example))
  }),
  run_test("5. row order does not change the result", {
    reversed <- example[rev(seq_len(nrow(example))), ]
    stopifnot(all.equal(analyze_operations(reversed), analyze_operations(example)))
  }),
  run_test("6. decimal timestamps", {
    data <- data.frame(operationtype = c("find", "find"), starttime = c(0.5, 1.25),
                       endtime = c(2.25, 3.5), stringsAsFactors = FALSE)
    result <- analyze_operations(data)  # durations are 1.75 and 2.25
    stopifnot(result$Min == 1.75, result$Max == 2.25, result$Mean == 2)
  }),
  run_test("7. rounding to 3 decimals happens after aggregation", {
    # Rounding each duration first would give a mean of 0; the true mean 0.000567 rounds to 0.001.
    data <- data.frame(operationtype = rep("find", 3), starttime = c(0, 0, 0),
                       endtime = c(0.0004, 0.0004, 0.0009), stringsAsFactors = FALSE)
    result <- analyze_operations(data)
    stopifnot(result$Mean == 0.001, result$Median == 0)
  }),
  run_test("8. new operation types, extra columns, one row per type", {
    data <- data.frame(operationtype = c("rename", "copy", "rename"), starttime = c(1, 2, 5),
                       endtime = c(4, 12, 6), user = c("a", "b", "c"), stringsAsFactors = FALSE)
    result <- analyze_operations(data)
    stopifnot(identical(result$operationtype, c("copy", "rename")))
    stopifnot(result$Max[result$operationtype == "rename"] == 3)
  }),
  run_test("9. output statistic columns come from calculate()", {
    stopifnot(identical(names(analyze_operations(example)), c("operationtype", names(calculate(1)))))
  }),
  run_test("10. missing file is reported", {
    expect_error(function() load_data("no_such_file.csv"), "Input file not found")
  }),
  run_test("11. missing and duplicate columns are reported", {
    expect_error(function() check_csv_lines(c("operationtype,starttime", "find,1")),
                 "Missing required column.*endtime")
    expect_error(function() check_csv_lines(c("operationtype,starttime,endtime,starttime", "find,1,5,1")),
                 "Duplicate column")
  }),
  run_test("12. empty dataset (header only) is reported", {
    expect_error(function() check_csv_lines("operationtype,starttime,endtime"), "no data rows")
  }),
  run_test("13. missing values, NaN and empty operation types are reported", {
    expect_error(function() check_csv_lines(c("operationtype,starttime,endtime", "find,,5")),
                 "Missing values")
    expect_error(function() check_csv_lines(c("operationtype,starttime,endtime", "find,NaN,5")),
                 "Missing values")
    expect_error(function() check_csv_lines(c("operationtype,starttime,endtime", "find,1,5", "   ,1,5")),
                 "Empty operation type")
  }),
  run_test("14. non-numeric and infinite timestamps are reported", {
    expect_error(function() check_csv_lines(c("operationtype,starttime,endtime", "find,abc,5")),
                 "Non-numeric values in column 'starttime'")
    expect_error(function() check_csv_lines(c("operationtype,starttime,endtime", "find,1,Inf")),
                 "Infinite values in column 'endtime'")
  }),
  run_test("15. negative and overflowing durations are reported; zero and negative timestamps pass", {
    expect_error(function() check_csv_lines(c("operationtype,starttime,endtime", "find,9,4")),
                 "Negative durations")
    expect_error(function() check_csv_lines(c("operationtype,starttime,endtime", "find,-1e308,1e308")),
                 "Non-finite durations")
    stopifnot(isTRUE(check_csv_lines(c("operationtype,starttime,endtime", "find,5,5"))))
    stopifnot(isTRUE(check_csv_lines(c("operationtype,starttime,endtime", "find,-5,-2"))))
  })
)

cat("\n", sum(results), "of", length(results), "tests passed\n")
if (!all(results)) {
  quit(status = 1)
}
