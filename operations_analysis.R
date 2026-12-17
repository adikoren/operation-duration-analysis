# operations_analysis.R
#
# Calculates the duration of each operation (endtime - starttime, in seconds)
# and summarizes the durations per operation type: Min, Max, Mean, Median.
#
# Usage (run from the repository root):
#   Rscript operations_analysis.R operations.csv              # saves results.csv
#   Rscript operations_analysis.R operations.csv my_out.csv   # custom output path

# ---- Configuration ---------------------------------------------------------

REQUIRED_COLUMNS <- c("operationtype", "starttime", "endtime")
TIMESTAMP_COLUMNS <- c("starttime", "endtime")
DEFAULT_OUTPUT_PATH <- "results.csv"
DECIMAL_PLACES <- 3

# Each statistic: the list NAME becomes the output column name, and the
# FUNCTION is applied to the durations of one operation type.
# To add a metric, add one line here, e.g.  Count = length
STATISTICS <- list(
  Min = min,
  Max = max,
  Mean = mean,
  Median = median
)

# ---- 1. Loading -------------------------------------------------------------

load_operations <- function(path) {
  if (!file.exists(path)) {
    stop("Input file not found: ", path, call. = FALSE)
  }
  if (file.access(path, mode = 4) != 0) {
    stop("Input file is not readable: ", path, call. = FALSE)
  }
  if (file.size(path) == 0) {
    stop("Input file is empty: ", path, call. = FALSE)
  }

  tryCatch(
    # colClasses = "character": we validate and convert the values ourselves.
    # check.names = FALSE: keep duplicate column names visible so we can reject them.
    # fileEncoding = "UTF-8-BOM": also handles CSV files saved by Excel.
    read.csv(
      path,
      colClasses = "character",
      check.names = FALSE,
      stringsAsFactors = FALSE,
      fileEncoding = "UTF-8-BOM"
    ),
    error = function(e) {
      stop("Could not parse CSV file '", path, "': ", conditionMessage(e), call. = FALSE)
    }
  )
}

# ---- 2. Validation ----------------------------------------------------------
# Every check stops at the first problem (fail-fast). Nothing is silently dropped.
# Row numbers in messages are data row numbers: 1 = first row after the header.

validate_operations <- function(data) {
  check_column_names(data)
  check_not_empty(data)
  check_missing_values(data)
  check_operation_types(data)
  check_timestamps(data)
  check_durations(data)
  invisible(TRUE)
}

stop_on_rows <- function(problem, rows) {
  shown <- paste(head(rows, 10), collapse = ", ")
  if (length(rows) > 10) {
    shown <- paste0(shown, ", ... (", length(rows), " rows in total)")
  }
  stop(problem, " at data row(s): ", shown, call. = FALSE)
}

check_column_names <- function(data) {
  column_names <- names(data)

  duplicated_names <- unique(column_names[duplicated(column_names)])
  if (length(duplicated_names) > 0) {
    stop("Duplicate column name(s) in CSV header: ",
         paste(duplicated_names, collapse = ", "), call. = FALSE)
  }

  missing_names <- setdiff(REQUIRED_COLUMNS, column_names)
  if (length(missing_names) > 0) {
    stop("Missing required column(s): ", paste(missing_names, collapse = ", "),
         ". Found columns: ", paste(column_names, collapse = ", "), call. = FALSE)
  }
  invisible(TRUE)
}

check_not_empty <- function(data) {
  if (nrow(data) == 0) {
    stop("The CSV file has a header but no data rows.", call. = FALSE)
  }
  invisible(TRUE)
}

check_missing_values <- function(data) {
  for (column in REQUIRED_COLUMNS) {
    values <- data[[column]]
    # is.na() catches the literal "NA"; !nzchar() catches empty fields.
    missing <- is.na(values) | !nzchar(values)
    if (any(missing)) {
      stop_on_rows(paste0("Missing value in column '", column, "'"), which(missing))
    }
  }
  invisible(TRUE)
}

check_operation_types <- function(data) {
  types <- data$operationtype
  # Empty strings were already rejected; here we catch "   " (spaces only).
  blank <- nzchar(types) & !nzchar(trimws(types))
  if (any(blank)) {
    stop_on_rows("Empty or whitespace-only operationtype", which(blank))
  }
  invisible(TRUE)
}

check_timestamps <- function(data) {
  for (column in TIMESTAMP_COLUMNS) {
    numbers <- suppressWarnings(as.numeric(data[[column]]))

    # NaN is also "not a number" for R, so exclude it here; it is reported below.
    not_numeric <- is.na(numbers) & !is.nan(numbers)
    if (any(not_numeric)) {
      stop_on_rows(paste0("Non-numeric value in column '", column, "'"), which(not_numeric))
    }

    not_finite <- !is.finite(numbers)
    if (any(not_finite)) {
      stop_on_rows(paste0("Non-finite value (Inf, -Inf or NaN) in column '", column, "'"),
                   which(not_finite))
    }
  }
  invisible(TRUE)
}

check_durations <- function(data) {
  durations <- calculate_durations(data)

  not_finite <- !is.finite(durations)
  if (any(not_finite)) {
    stop_on_rows("Non-finite duration (endtime - starttime is not a finite number)",
                 which(not_finite))
  }

  negative <- durations < 0
  if (any(negative)) {
    stop_on_rows("endtime is earlier than starttime (negative duration)", which(negative))
  }
  invisible(TRUE)
}

# ---- 3. Calculation ---------------------------------------------------------

# Vectorized: subtracts the whole starttime column from the endtime column at once.
calculate_durations <- function(data) {
  as.numeric(data$endtime) - as.numeric(data$starttime)
}

# Applies every statistic in the list to one vector of durations.
# Returns a named numeric vector, e.g. c(Min = 4, Max = 7, Mean = 5.5, Median = 5.5).
calculate_statistics <- function(durations, statistics = STATISTICS) {
  sapply(statistics, function(statistic) statistic(durations))
}

# ---- 4. Analysis (group by operation type) ----------------------------------

analyze_operations <- function(data, statistics = STATISTICS) {
  durations <- calculate_durations(data)

  # split() groups the durations by operation type: a named list, one element per type.
  durations_by_type <- split(durations, data$operationtype)

  # One named numeric vector of statistics per operation type.
  stats_by_type <- lapply(durations_by_type, calculate_statistics, statistics = statistics)

  # rbind stacks them into a matrix: one row per type, one column per statistic.
  # Rounding happens here, after aggregation, never on the individual durations.
  stats_matrix <- round(do.call(rbind, stats_by_type), DECIMAL_PLACES)

  # Convert the matrix into a regular data frame with the type as the first column.
  data.frame(
    operationtype = rownames(stats_matrix),
    stats_matrix,
    row.names = NULL,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

# Full pipeline without any printing or saving (used by run_analysis and tests).
calculate_results <- function(input_path, statistics = STATISTICS) {
  data <- load_operations(input_path)
  validate_operations(data)
  analyze_operations(data, statistics = statistics)
}

# ---- 5. Output and execution ------------------------------------------------

print_results <- function(results) {
  print(results, row.names = FALSE)
}

save_results <- function(results, path) {
  write.csv(results, path, row.names = FALSE)
}

run_analysis <- function(input_path, output_path = DEFAULT_OUTPUT_PATH) {
  results <- calculate_results(input_path)
  print_results(results)
  save_results(results, output_path)
  cat("\nResults saved to:", output_path, "\n")
  invisible(results)
}

main <- function() {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) < 1 || length(args) > 2) {
    stop("Usage: Rscript operations_analysis.R <input.csv> [output.csv]", call. = FALSE)
  }
  input_path <- args[1]
  output_path <- if (length(args) == 2) args[2] else DEFAULT_OUTPUT_PATH
  run_analysis(input_path, output_path)
}

# Run main() only when this file is executed directly (Rscript operations_analysis.R ...).
# When tests.R calls source() on this file, sys.nframe() is greater than 0, so main() is skipped.
if (sys.nframe() == 0L) {
  main()
}
