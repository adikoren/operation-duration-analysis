# tests.R
#
# Automated tests for operations_analysis.R. Base R only.
# Run from the repository root:
#   Rscript tests.R
#
# Test files are created in temporary locations and deleted afterwards.
# The original operations.csv is only read, never written.

if (!file.exists("operations_analysis.R") || !file.exists("operations.csv")) {
  stop("Run the tests from the repository root: Rscript tests.R", call. = FALSE)
}

# Loads the functions. main() is NOT executed because this is sourced, not run with Rscript.
source("operations_analysis.R")

SCRIPT_PATH <- normalizePath("operations_analysis.R")
EXAMPLE_PATH <- normalizePath("operations.csv")

# The expected results of the original assignment (rounded to 3 decimals).
EXPECTED_EXAMPLE <- data.frame(
  operationtype = c("delete", "find", "update"),
  Min = c(4, 2, 7),
  Max = c(7, 5, 7),
  Mean = c(5.5, 3.667, 7),
  Median = c(5.5, 4, 7),
  stringsAsFactors = FALSE
)

# ---- Test helpers -----------------------------------------------------------

# Writes the given lines to a temporary CSV file, runs `code(path)`,
# and deletes the temporary file afterwards (even if the code fails).
with_csv_file <- function(csv_lines, code) {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  writeLines(csv_lines, path)
  code(path)
}

# Writes the given lines to a temporary file as raw UTF-8 bytes, runs `code(path)`,
# and deletes the file afterwards. Raw bytes keep the test independent of the locale.
with_raw_file <- function(raw_bytes, code) {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  writeBin(raw_bytes, path)
  code(path)
}

# UTF-8 bytes of the lines, joined with newlines and ending with a newline.
utf8_bytes <- function(lines) {
  charToRaw(paste0(paste(lines, collapse = "\n"), "\n"))
}

# Runs a CSV (given as lines of text) through the full pipeline (load, validate, analyze).
results_for_lines <- function(csv_lines, statistics = STATISTICS) {
  with_raw_file(utf8_bytes(csv_lines), function(path) {
    calculate_results(path, statistics = statistics)
  })
}

# A non-ASCII operation type ("שלום"), written with \u escapes so this file stays ASCII.
HEBREW_TYPE <- "שלום"
Encoding(HEBREW_TYPE) <- "UTF-8"  # explicit mark: some locales do not mark \u escapes
UTF8_BOM <- as.raw(c(0xef, 0xbb, 0xbf))

# Checks that `code()` fails and that the error message matches `pattern`.
expect_error_matching <- function(code, pattern) {
  message <- tryCatch(
    {
      code()
      NULL
    },
    error = function(e) conditionMessage(e)
  )
  if (is.null(message)) {
    stop("Expected an error matching '", pattern, "', but no error was raised.")
  }
  if (!grepl(pattern, message, ignore.case = TRUE)) {
    stop("Wrong error message. Expected pattern '", pattern, "' but got: ", message)
  }
  invisible(message)
}

# Runs operations_analysis.R as a separate process, like a user would.
# Returns the exit status and the console output (stdout + stderr).
run_script <- function(script_args) {
  # system2() warns when the script exits with an error. The error tests expect that,
  # so the warning is suppressed here; the exit status is still checked by each test.
  output <- suppressWarnings(system2(
    file.path(R.home("bin"), "Rscript"),
    args = vapply(c(SCRIPT_PATH, script_args), shQuote, character(1)),
    stdout = TRUE,
    stderr = TRUE
  ))
  status <- attr(output, "status")
  if (is.null(status)) {
    status <- 0L
  }
  list(status = status, output = output)
}

# ---- Unit tests: calculations -----------------------------------------------

test_durations_are_end_minus_start <- function() {
  data <- data.frame(
    starttime = c("1", "3"),
    endtime = c("5", "8"),
    stringsAsFactors = FALSE
  )
  stopifnot("durations should be 4 and 5" = all.equal(calculate_durations(data), c(4, 5)))
}

test_statistics_single_value <- function() {
  stats <- calculate_statistics(3)
  stopifnot(all.equal(stats, c(Min = 3, Max = 3, Mean = 3, Median = 3)))
}

test_median_odd_count <- function() {
  stats <- calculate_statistics(c(1, 9, 2))
  stopifnot("median of 1, 2, 9 should be 2" = stats[["Median"]] == 2)
}

test_median_even_count <- function() {
  stats <- calculate_statistics(c(1, 2, 3, 10))
  stopifnot("median of 1, 2, 3, 10 should be 2.5" = stats[["Median"]] == 2.5)
}

test_identical_durations <- function() {
  stats <- calculate_statistics(c(4, 4, 4))
  stopifnot(all.equal(stats, c(Min = 4, Max = 4, Mean = 4, Median = 4)))
}

test_zero_duration_operations <- function() {
  results <- results_for_lines(c(
    "operationtype,starttime,endtime",
    "find,5,5",
    "find,2,2",
    "find,1,7"
  ))
  expected <- data.frame(
    operationtype = "find", Min = 0, Max = 6, Mean = 2, Median = 0,
    stringsAsFactors = FALSE
  )
  stopifnot(all.equal(results, expected))
}

test_decimal_timestamps <- function() {
  results <- results_for_lines(c(
    "operationtype,starttime,endtime",
    "find,0.5,2.25",
    "find,1.25,3.5"
  ))
  # Durations are 1.75 and 2.25 -> Min 1.75, Max 2.25, Mean 2, Median 2
  expected <- data.frame(
    operationtype = "find", Min = 1.75, Max = 2.25, Mean = 2, Median = 2,
    stringsAsFactors = FALSE
  )
  stopifnot(all.equal(results, expected))
}

test_single_operation <- function() {
  results <- results_for_lines(c(
    "operationtype,starttime,endtime",
    "update,10,17"
  ))
  expected <- data.frame(
    operationtype = "update", Min = 7, Max = 7, Mean = 7, Median = 7,
    stringsAsFactors = FALSE
  )
  stopifnot(all.equal(results, expected))
}

test_original_assignment_example <- function() {
  results <- calculate_results(EXAMPLE_PATH)
  stopifnot("results must match the expected table" = isTRUE(all.equal(results, EXPECTED_EXAMPLE)))
}

test_new_operation_types_are_grouped <- function() {
  results <- results_for_lines(c(
    "operationtype,starttime,endtime",
    "rename,1,4",
    "copy,2,12",
    "rename,5,6"
  ))
  stopifnot("one row per type, sorted by name" =
              identical(results$operationtype, c("copy", "rename")))
  stopifnot("copy should have duration 10" = results$Min[results$operationtype == "copy"] == 10)
  stopifnot("rename durations are 3 and 1" = results$Max[results$operationtype == "rename"] == 3)
}

test_unsorted_input_gives_same_results <- function() {
  sorted_results <- calculate_results(EXAMPLE_PATH)
  shuffled_lines <- c(
    "operationtype,starttime,endtime",
    "update,1,8",
    "delete,7,11",
    "find,4,6",
    "delete,2,9",
    "find,3,8",
    "find,1,5"
  )
  shuffled_results <- results_for_lines(shuffled_lines)
  stopifnot(all.equal(shuffled_results, sorted_results))
}

test_additional_rows_and_columns_are_allowed <- function() {
  results <- results_for_lines(c(
    "user,operationtype,starttime,endtime,server",
    "ann,find,1,5,a",
    "bob,find,3,8,b",
    "ann,delete,2,9,a",
    "bob,find,4,6,b",
    "ann,update,1,8,a",
    "bob,delete,7,11,b"
  ))
  stopifnot("extra columns must not change the statistics" =
              isTRUE(all.equal(results, EXPECTED_EXAMPLE)))
}

test_rounding_to_three_decimals <- function() {
  # Durations 1, 2, 2 -> mean 1.6666... -> 1.667
  # Durations 1, 1, 2 -> mean 1.3333... -> 1.333
  results <- results_for_lines(c(
    "operationtype,starttime,endtime",
    "a,0,1",
    "a,0,2",
    "a,0,2",
    "b,0,1",
    "b,0,1",
    "b,0,2"
  ))
  stopifnot("mean of a should be 1.667" = results$Mean[results$operationtype == "a"] == 1.667)
  stopifnot("mean of b should be 1.333" = results$Mean[results$operationtype == "b"] == 1.333)
}

test_rounding_happens_after_aggregation <- function() {
  # Individual durations 0.0004, 0.0004, 0.0009 must NOT be rounded first.
  # Mean of unrounded values = 0.000567 -> 0.001
  # (rounding each duration first would give 0, 0, 0.001 -> mean 0.000333 -> 0)
  results <- results_for_lines(c(
    "operationtype,starttime,endtime",
    "find,0,0.0004",
    "find,0,0.0004",
    "find,0,0.0009"
  ))
  stopifnot("mean must be rounded from the unrounded durations" =
              results$Mean == 0.001)
  stopifnot("median of unrounded durations 0.0004 rounds to 0" =
              results$Median == 0)
}

test_custom_statistic_adds_a_column <- function() {
  # Adding a metric only requires a new entry in the statistics list.
  statistics_with_count <- c(STATISTICS, list(Count = length))
  results <- calculate_results(EXAMPLE_PATH, statistics = statistics_with_count)
  stopifnot("Count column should be added" = "Count" %in% names(results))
  stopifnot("Count for delete should be 2" = results$Count[results$operationtype == "delete"] == 2)
}

test_negative_timestamps_are_allowed <- function() {
  results <- results_for_lines(c(
    "operationtype,starttime,endtime",
    "find,-5,-2"
  ))
  stopifnot("duration of -5 to -2 is 3" = results$Min == 3)
}

# ---- Validation tests -------------------------------------------------------

test_missing_file_is_reported <- function() {
  expect_error_matching(
    function() calculate_results("this_file_does_not_exist.csv"),
    "Input file not found"
  )
}

test_empty_file_is_reported <- function() {
  with_csv_file(character(0), function(path) {
    expect_error_matching(function() calculate_results(path), "Input file is empty")
  })
}

test_empty_dataset_is_reported <- function() {
  expect_error_matching(
    function() results_for_lines("operationtype,starttime,endtime"),
    "no data rows"
  )
}

test_missing_required_column_is_reported <- function() {
  expect_error_matching(
    function() results_for_lines(c("operationtype,starttime", "find,1")),
    "Missing required column.*endtime"
  )
}

test_duplicate_column_is_reported <- function() {
  expect_error_matching(
    function() results_for_lines(c("operationtype,starttime,endtime,starttime", "find,1,5,1")),
    "Duplicate column.*starttime"
  )
}

test_empty_value_is_reported <- function() {
  expect_error_matching(
    function() results_for_lines(c(
      "operationtype,starttime,endtime",
      "find,1,5",
      "find,,8"
    )),
    "Missing value in column 'starttime' at data row\\(s\\): 2"
  )
}

test_na_literal_is_reported_as_missing <- function() {
  expect_error_matching(
    function() results_for_lines(c("operationtype,starttime,endtime", "find,1,NA")),
    "Missing value in column 'endtime'"
  )
}

test_empty_operation_type_is_reported <- function() {
  expect_error_matching(
    function() results_for_lines(c("operationtype,starttime,endtime", ",1,5")),
    "Missing value in column 'operationtype'"
  )
}

test_whitespace_operation_type_is_reported <- function() {
  expect_error_matching(
    function() results_for_lines(c("operationtype,starttime,endtime", "   ,1,5")),
    "whitespace-only operationtype"
  )
}

test_non_numeric_timestamp_is_reported <- function() {
  expect_error_matching(
    function() results_for_lines(c("operationtype,starttime,endtime", "find,abc,5")),
    "Non-numeric value in column 'starttime'"
  )
}

test_infinite_timestamp_is_reported <- function() {
  expect_error_matching(
    function() results_for_lines(c("operationtype,starttime,endtime", "find,1,Inf")),
    "Non-finite value.*endtime"
  )
}

test_nan_timestamp_is_reported <- function() {
  expect_error_matching(
    function() results_for_lines(c("operationtype,starttime,endtime", "find,NaN,5")),
    "Non-finite value.*starttime"
  )
}

test_overflowing_duration_is_reported <- function() {
  # Both timestamps are finite, but endtime - starttime overflows to Inf.
  expect_error_matching(
    function() results_for_lines(c("operationtype,starttime,endtime", "find,-1e308,1e308")),
    "Non-finite duration"
  )
}

test_end_before_start_is_reported <- function() {
  expect_error_matching(
    function() results_for_lines(c(
      "operationtype,starttime,endtime",
      "find,1,5",
      "find,9,4"
    )),
    "earlier than starttime.*row\\(s\\): 2"
  )
}

test_error_reports_row_numbers <- function() {
  expect_error_matching(
    function() results_for_lines(c(
      "operationtype,starttime,endtime",
      "find,1,5",
      "find,2,6",
      "find,x,7"
    )),
    "row\\(s\\): 3"
  )
}

# ---- Integration tests (command line) ---------------------------------------

test_cli_example_writes_expected_csv <- function() {
  original_lines <- readLines(EXAMPLE_PATH)
  output_path <- tempfile(fileext = ".csv")
  on.exit(unlink(output_path), add = TRUE)

  run <- run_script(c(EXAMPLE_PATH, output_path))

  stopifnot("script should exit with status 0" = run$status == 0)
  stopifnot("console should show the delete row" = any(grepl("delete", run$output)))
  saved <- read.csv(output_path)
  stopifnot("saved CSV should match the expected table" =
              isTRUE(all.equal(saved, EXPECTED_EXAMPLE)))
  stopifnot("original input file must not be modified" =
              identical(readLines(EXAMPLE_PATH), original_lines))
}

test_cli_default_output_is_results_csv <- function() {
  # Run in an empty temporary folder so the repository's results.csv is not touched.
  repo_dir <- getwd()
  work_dir <- tempfile("analysis_work_")
  dir.create(work_dir)
  on.exit({
    setwd(repo_dir)
    unlink(work_dir, recursive = TRUE)
  })

  setwd(work_dir)
  run <- run_script(EXAMPLE_PATH)
  setwd(repo_dir)

  stopifnot("script should exit with status 0" = run$status == 0)
  stopifnot("results.csv should be created in the working directory" =
              file.exists(file.path(work_dir, "results.csv")))
}

test_cli_without_arguments_shows_usage <- function() {
  run <- run_script(character(0))
  stopifnot("script should fail without arguments" = run$status != 0)
  stopifnot("usage message should be shown" = any(grepl("Usage", run$output)))
}

test_cli_missing_file_fails <- function() {
  run <- run_script("this_file_does_not_exist.csv")
  stopifnot("script should fail for a missing file" = run$status != 0)
  stopifnot("error should mention the missing file" = any(grepl("not found", run$output)))
}

test_sourcing_does_not_run_main <- function() {
  # If main() ran while sourcing, it would print the table or fail on missing arguments.
  output <- capture.output(source("operations_analysis.R"))
  stopifnot("sourcing must not print anything" = length(output) == 0)
}

# ---- Encoding, file format and output safety tests --------------------------

test_utf8_bom_is_accepted <- function() {
  bytes <- c(UTF8_BOM, utf8_bytes(c("operationtype,starttime,endtime", "find,1,5", "find,3,8")))
  with_raw_file(bytes, function(path) {
    results <- calculate_results(path)
    expected <- data.frame(operationtype = "find", Min = 4, Max = 5, Mean = 4.5, Median = 4.5,
                           stringsAsFactors = FALSE)
    stopifnot("a UTF-8 BOM must not change the header or the results" =
                isTRUE(all.equal(results, expected)))
  })
}

test_missing_final_newline_is_accepted <- function() {
  bytes <- charToRaw("operationtype,starttime,endtime\nfind,1,5\nfind,3,8")
  with_raw_file(bytes, function(path) {
    results <- calculate_results(path)
    stopifnot("the last line without a newline must still be read" =
                results$Min == 4 && results$Max == 5)
  })
}

test_non_ascii_operation_types_are_kept <- function() {
  results <- results_for_lines(c(
    "operationtype,starttime,endtime",
    paste0(HEBREW_TYPE, ",1,5"),
    paste0(HEBREW_TYPE, ",2,4")
  ))
  stopifnot("Hebrew operation type must be kept unchanged" =
              identical(enc2utf8(results$operationtype), HEBREW_TYPE))
  stopifnot("durations of the Hebrew type are 4 and 2" = results$Min == 2 && results$Max == 4)
}

test_invalid_utf8_is_reported <- function() {
  bytes <- c(
    utf8_bytes(c("operationtype,starttime,endtime", "find,1,5")),
    charToRaw("find,"), as.raw(0xff), charToRaw(",8\n")
  )
  with_raw_file(bytes, function(path) {
    expect_error_matching(function() calculate_results(path),
                          "not valid UTF-8 text \\(line 3\\)")
  })
}

test_non_breaking_space_operation_type_is_reported <- function() {
  expect_error_matching(
    function() results_for_lines(c("operationtype,starttime,endtime", " ,1,5")),
    "whitespace-only operationtype"
  )
}

test_row_with_extra_field_is_reported <- function() {
  expect_error_matching(
    function() results_for_lines(c(
      "operationtype,starttime,endtime",
      "find,1,5",
      "find,3,8,extra"
    )),
    "Wrong number of fields.*row\\(s\\): 2"
  )
}

test_row_with_missing_field_is_reported <- function() {
  expect_error_matching(
    function() results_for_lines(c("operationtype,starttime,endtime", "find,1")),
    "Wrong number of fields.*row\\(s\\): 1"
  )
}

test_operation_types_are_sorted_in_byte_order <- function() {
  # Byte order is the same in every locale: "Delete" (uppercase) sorts before "find".
  results <- results_for_lines(c(
    "operationtype,starttime,endtime",
    "find,1,5",
    "Delete,2,4",
    "update,1,2"
  ))
  stopifnot("types must be in byte order" =
              identical(results$operationtype, c("Delete", "find", "update")))
}

test_cli_hebrew_output_is_utf8 <- function() {
  input_path <- tempfile(fileext = ".csv")
  output_path <- tempfile(fileext = ".csv")
  on.exit(unlink(c(input_path, output_path)), add = TRUE)
  writeBin(utf8_bytes(c("operationtype,starttime,endtime",
                        paste0(HEBREW_TYPE, ",1,5"), paste0(HEBREW_TYPE, ",2,4"))),
           input_path)

  run <- run_script(c(input_path, output_path))

  stopifnot("script should exit with status 0" = run$status == 0)
  saved <- readLines(output_path, warn = FALSE)
  stopifnot("saved CSV must be valid UTF-8" = all(validUTF8(saved)))
  # Compare bytes: the expected bytes are exactly the UTF-8 encoding of the Hebrew row.
  stopifnot("Hebrew row must be written unchanged" =
              identical(charToRaw(saved[2]),
                        charToRaw(paste0("\"", HEBREW_TYPE, "\",2,4,3,3"))))
}

test_cli_output_same_as_input_is_refused <- function() {
  work_file <- tempfile(fileext = ".csv")
  on.exit(unlink(work_file), add = TRUE)
  file.copy(EXAMPLE_PATH, work_file)
  original_lines <- readLines(work_file)

  # The same file, also written through a different path spelling ("./").
  same_file_other_spelling <- file.path(dirname(work_file), ".", basename(work_file))
  for (output in c(work_file, same_file_other_spelling)) {
    run <- run_script(c(work_file, output))
    stopifnot("script should refuse to overwrite its input" = run$status != 0)
    stopifnot("error should explain the overwrite risk" = any(grepl("same file", run$output)))
  }
  stopifnot("input file must be unchanged" = identical(readLines(work_file), original_lines))
}

test_cli_missing_output_folder_is_refused <- function() {
  missing_folder <- tempfile("no_such_folder_")
  run <- run_script(c(EXAMPLE_PATH, file.path(missing_folder, "out.csv")))

  stopifnot("script should fail for a missing output folder" = run$status != 0)
  stopifnot("error should name the missing folder" =
              any(grepl("Output folder does not exist", run$output)))
  stopifnot("no results should be printed before the failure" =
              !any(grepl("operationtype", run$output)))
}

# ---- Test runner ------------------------------------------------------------

run_test <- function(name, test_function) {
  error_message <- tryCatch(
    {
      test_function()
      NULL
    },
    error = function(e) conditionMessage(e)
  )
  if (is.null(error_message)) {
    cat("[PASS]", name, "\n")
    TRUE
  } else {
    cat("[FAIL]", name, "\n        ", error_message, "\n")
    FALSE
  }
}

tests <- list(
  "Durations are endtime minus starttime" = test_durations_are_end_minus_start,
  "Statistics for a single value" = test_statistics_single_value,
  "Median with an odd number of values" = test_median_odd_count,
  "Median with an even number of values" = test_median_even_count,
  "Identical durations" = test_identical_durations,
  "Zero-duration operations" = test_zero_duration_operations,
  "Decimal timestamps" = test_decimal_timestamps,
  "Single operation" = test_single_operation,
  "Original assignment example" = test_original_assignment_example,
  "New operation types are grouped" = test_new_operation_types_are_grouped,
  "Unsorted input gives same results" = test_unsorted_input_gives_same_results,
  "Additional rows and columns" = test_additional_rows_and_columns_are_allowed,
  "Rounding to three decimals" = test_rounding_to_three_decimals,
  "Rounding happens after aggregation" = test_rounding_happens_after_aggregation,
  "Custom statistic adds a column" = test_custom_statistic_adds_a_column,
  "Negative timestamps are allowed" = test_negative_timestamps_are_allowed,
  "Missing file is reported" = test_missing_file_is_reported,
  "Empty file is reported" = test_empty_file_is_reported,
  "Empty dataset is reported" = test_empty_dataset_is_reported,
  "Missing required column is reported" = test_missing_required_column_is_reported,
  "Duplicate column is reported" = test_duplicate_column_is_reported,
  "Empty value is reported" = test_empty_value_is_reported,
  "NA literal is reported as missing" = test_na_literal_is_reported_as_missing,
  "Empty operation type is reported" = test_empty_operation_type_is_reported,
  "Whitespace-only operation type is reported" = test_whitespace_operation_type_is_reported,
  "Non-numeric timestamp is reported" = test_non_numeric_timestamp_is_reported,
  "Infinite timestamp is reported" = test_infinite_timestamp_is_reported,
  "NaN timestamp is reported" = test_nan_timestamp_is_reported,
  "Overflowing duration is reported" = test_overflowing_duration_is_reported,
  "End before start is reported" = test_end_before_start_is_reported,
  "Error messages include row numbers" = test_error_reports_row_numbers,
  "CLI: example writes expected CSV" = test_cli_example_writes_expected_csv,
  "CLI: default output is results.csv" = test_cli_default_output_is_results_csv,
  "CLI: no arguments shows usage" = test_cli_without_arguments_shows_usage,
  "CLI: missing file fails" = test_cli_missing_file_fails,
  "Sourcing does not run main()" = test_sourcing_does_not_run_main,
  "UTF-8 BOM is accepted" = test_utf8_bom_is_accepted,
  "Missing final newline is accepted" = test_missing_final_newline_is_accepted,
  "Non-ASCII operation types are kept" = test_non_ascii_operation_types_are_kept,
  "Invalid UTF-8 is reported with line number" = test_invalid_utf8_is_reported,
  "Non-breaking-space operation type is reported" = test_non_breaking_space_operation_type_is_reported,
  "Row with an extra field is reported" = test_row_with_extra_field_is_reported,
  "Row with a missing field is reported" = test_row_with_missing_field_is_reported,
  "Operation types are sorted in byte order" = test_operation_types_are_sorted_in_byte_order,
  "CLI: Hebrew output is valid UTF-8" = test_cli_hebrew_output_is_utf8,
  "CLI: output equal to input is refused" = test_cli_output_same_as_input_is_refused,
  "CLI: missing output folder is refused" = test_cli_missing_output_folder_is_refused
)

cat("Running", length(tests), "tests\n\n")
outcomes <- vapply(names(tests), function(name) run_test(name, tests[[name]]), logical(1))

passed <- sum(outcomes)
failed <- length(outcomes) - passed
cat("\n========================================\n")
cat("Test summary:", passed, "passed,", failed, "failed,", length(outcomes), "total\n")

if (failed > 0) {
  cat("FAILED tests:\n")
  cat(paste0("  - ", names(outcomes)[!outcomes], collapse = "\n"), "\n")
  quit(status = 1)
}
cat("All tests passed.\n")
