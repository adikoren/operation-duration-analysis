# operations_analysis.R
# Duration of each operation (endtime - starttime, seconds), summarized per operation type.
# Assumption: the input is a standard, well-formed CSV file (header row, comma separators).
#
# Usage (from the repository root):
#   Rscript operations_analysis.R operations.csv    # prints the results and writes results.csv

# Statistics for one group of durations. To add a statistic, add one line here:
# the names become the output column names, so nothing else has to change.
calculate <- function(durations) {
  c(Min = min(durations), Max = max(durations),
    Mean = mean(durations), Median = median(durations))
}

# Reads the CSV file into a data frame.
load_data <- function(path) {
  if (!file.exists(path)) {
    stop("Input file not found: ", path, call. = FALSE)
  }
  # check.names = FALSE keeps duplicate column names visible, so they can be reported.
  read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
}

# Checks the data; stops with a clear message at the first problem (fail-fast).
validate_data <- function(data) {
  required <- c("operationtype", "starttime", "endtime")

  if (anyDuplicated(names(data)) > 0) {
    stop("Duplicate column name in the CSV header", call. = FALSE)
  }
  missing_columns <- setdiff(required, names(data))
  if (length(missing_columns) > 0) {
    stop("Missing required column(s): ", paste(missing_columns, collapse = ", "), call. = FALSE)
  }
  if (nrow(data) == 0) {
    stop("The CSV file has no data rows", call. = FALSE)
  }
  # In R, NA and NaN both count as missing.
  if (any(is.na(data[required]))) {
    stop("Missing values (empty fields, NA or NaN) in the required columns", call. = FALSE)
  }
  if (any(trimws(data$operationtype) == "")) {
    stop("Empty operation type (blank or only spaces)", call. = FALSE)
  }

  # read.csv() returns a text column when any value in it is not a number.
  for (column in c("starttime", "endtime")) {
    if (!is.numeric(data[[column]])) {
      stop("Non-numeric values in column '", column, "'", call. = FALSE)
    }
    if (any(is.infinite(data[[column]]))) {
      stop("Infinite values in column '", column, "'", call. = FALSE)
    }
  }

  # Durations must be finite and not negative (zero is allowed).
  duration <- data$endtime - data$starttime
  if (any(!is.finite(duration))) {
    stop("Non-finite durations (endtime - starttime is too large)", call. = FALSE)
  }
  if (any(duration < 0)) {
    stop("Negative durations: endtime is earlier than starttime", call. = FALSE)
  }
  invisible(TRUE)
}

# Groups the operations by type and calculates the statistics for each group.
analyze_operations <- function(data) {
  data$duration <- data$endtime - data$starttime

  # aggregate() calls calculate() once per operation type. The statistics come back as
  # one matrix column named "duration", with one row per operation type.
  stats <- aggregate(duration ~ operationtype, data = data, FUN = calculate)

  # Round after aggregation, then put the type names next to the statistics.
  data.frame(operationtype = stats$operationtype, round(stats$duration, 3))
}

main <- function() {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) != 1) {
    stop("Usage: Rscript operations_analysis.R <input.csv>", call. = FALSE)
  }
  input_path <- args[1]
  output_path <- "results.csv"

  # Never overwrite the input: if it is results.csv, refuse to run.
  # normalizePath() turns both names into full paths, so "./results.csv" is caught too.
  if (normalizePath(input_path, mustWork = FALSE) ==
      file.path(normalizePath("."), output_path)) {
    stop("The input file is results.csv, the output file. Rename the input file.", call. = FALSE)
  }

  data <- load_data(input_path)
  validate_data(data)
  results <- analyze_operations(data)

  write.csv(results, output_path, row.names = FALSE)  # write first: a bad path fails cleanly
  print(results, row.names = FALSE)
  cat("\nResults saved to:", output_path, "\n")
}

# Run main() only when executed with Rscript; tests.R sources this file without running it.
if (sys.nframe() == 0L) {
  main()
}
