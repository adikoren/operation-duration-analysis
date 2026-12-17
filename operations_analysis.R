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

# Characters that make an operation type "blank": tab, newline, carriage return, space,
# non-breaking space, the Unicode space range U+2000..U+200B, and the ideographic space.
BLANK_CHARACTERS <- intToUtf8(
  c(0x09, 0x0a, 0x0d, 0x20, 0x00a0, 0x2000:0x200b, 0x3000),
  multiple = TRUE
)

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

  lines <- read_text_lines(path)
  check_field_counts(lines)
  parse_csv_lines(lines, path)
}

# Reads the file as raw UTF-8 text. Invalid bytes are an error, never silently skipped.
read_text_lines <- function(path) {
  lines <- tryCatch(
    readLines(path, warn = FALSE, encoding = "UTF-8"),
    error = function(e) {
      stop("Could not read input file '", path, "': ", conditionMessage(e), call. = FALSE)
    }
  )

  invalid <- which(!validUTF8(lines))
  if (length(invalid) > 0) {
    stop("Input file is not valid UTF-8 text (line ", invalid[1],
         "). Save the CSV file as UTF-8.", call. = FALSE)
  }

  lines <- remove_utf8_bom(lines)
  Encoding(lines) <- "UTF-8"
  lines
}

# Excel can write a UTF-8 byte-order mark (3 bytes) at the start of the file.
# It is removed at the byte level, so the result does not depend on the locale.
remove_utf8_bom <- function(lines) {
  bom <- as.raw(c(0xef, 0xbb, 0xbf))
  first_bytes <- charToRaw(lines[1])
  if (length(first_bytes) >= 3 && identical(first_bytes[1:3], bom)) {
    lines[1] <- rawToChar(first_bytes[-(1:3)])
  }
  lines
}

# read.csv() silently shifts columns when a row has more fields than the header.
# count.fields() counts the fields of every non-blank line, so we can reject mismatches clearly.
check_field_counts <- function(lines) {
  connection <- textConnection(lines, encoding = "UTF-8")
  on.exit(close(connection))
  field_counts <- count.fields(connection, sep = ",", quote = "\"", blank.lines.skip = TRUE)

  header_count <- field_counts[1]
  data_counts <- field_counts[-1]
  wrong_rows <- which(is.na(data_counts) | data_counts != header_count)
  if (length(wrong_rows) > 0) {
    stop_on_rows(paste0("Wrong number of fields (the header has ", header_count, ")"),
                 wrong_rows)
  }
  invisible(TRUE)
}

# Parses the already validated lines into a data frame of character columns.
parse_csv_lines <- function(lines, path) {
  # encoding = "UTF-8" keeps non-ASCII text intact in every locale (a plain text= argument
  # would turn Hebrew into <U+...> escapes under the C locale).
  connection <- textConnection(lines, encoding = "UTF-8")
  on.exit(close(connection))

  data <- tryCatch(
    # colClasses = "character": we validate and convert the values ourselves.
    # check.names = FALSE: keep duplicate column names visible so we can reject them.
    # Warnings are turned into errors so no row can be lost silently.
    withCallingHandlers(
      read.csv(
        connection,
        colClasses = "character",
        check.names = FALSE,
        stringsAsFactors = FALSE
      ),
      warning = function(w) stop(conditionMessage(w), call. = FALSE)
    ),
    error = function(e) {
      stop("Could not parse CSV file '", path, "': ", conditionMessage(e), call. = FALSE)
    }
  )

  # The input was validated as UTF-8, so mark the names and values as UTF-8 too.
  Encoding(names(data)) <- "UTF-8"
  for (column in names(data)) {
    Encoding(data[[column]]) <- "UTF-8"
  }
  data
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
  # trimws() only removes ASCII spaces, so remove every blank character explicitly
  # (fixed = TRUE avoids regular-expression locale issues).
  without_blanks <- types
  for (blank_char in BLANK_CHARACTERS) {
    without_blanks <- gsub(blank_char, "", without_blanks, fixed = TRUE)
  }
  blank <- nzchar(types) & !nzchar(without_blanks)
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

# Refuses output paths that would overwrite the input, or that point into a missing folder.
check_output_path <- function(input_path, output_path) {
  if (dir.exists(output_path)) {
    stop("Output path is a folder, not a file: ", output_path, call. = FALSE)
  }

  output_dir <- dirname(output_path)
  if (!dir.exists(output_dir)) {
    stop("Output folder does not exist: ", output_dir, call. = FALSE)
  }

  full_input <- normalizePath(input_path, mustWork = FALSE)
  full_output <- file.path(normalizePath(output_dir), basename(output_path))
  # Case-insensitive file systems (macOS default) can name the same file in two ways.
  same_file <- identical(full_input, full_output) ||
    (file.exists(output_path) && tolower(full_input) == tolower(full_output))
  if (same_file) {
    stop("Output path is the same file as the input, which would overwrite the input data: ",
         output_path, call. = FALSE)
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

  # Fixed byte-order sorting: the row order is the same on every machine and locale.
  types <- data$operationtype
  type_levels <- sort(unique(types), method = "radix")

  # split() groups the durations by operation type: a named list, one element per type.
  durations_by_type <- split(durations, factor(types, levels = type_levels))

  # One named numeric vector of statistics per operation type.
  stats_by_type <- lapply(durations_by_type, calculate_statistics, statistics = statistics)

  # rbind stacks them into a matrix: one row per type, one column per statistic.
  # unname() keeps the type names out of the matrix: under a C locale, rbind() cannot
  # translate non-ASCII names, so the type names are added from type_levels instead.
  # Rounding happens here, after aggregation, never on the individual durations.
  stats_matrix <- round(do.call(rbind, unname(stats_by_type)), DECIMAL_PLACES)

  # Convert the matrix into a regular data frame with the type as the first column.
  # type_levels is in the same order as the rows, because split() follows the factor levels.
  data.frame(
    operationtype = type_levels,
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
  # useBytes = TRUE writes the UTF-8 bytes unchanged, so non-ASCII operation types
  # are written correctly in every locale (write.csv() would escape them under C).
  writeLines(enc2utf8(format_csv_lines(results)), path, useBytes = TRUE)
}

# Formats the results as CSV lines in the same layout as write.csv():
# quoted text, unquoted numbers, quoted header.
format_csv_lines <- function(results) {
  quote_text <- function(x) paste0('"', gsub('"', '""', x, fixed = TRUE), '"')
  columns <- lapply(results, function(column) {
    if (is.numeric(column)) as.character(column) else quote_text(column)
  })
  header <- paste(quote_text(names(results)), collapse = ",")
  c(header, do.call(paste, c(columns, sep = ",")))
}

run_analysis <- function(input_path, output_path = DEFAULT_OUTPUT_PATH) {
  # Checked first, so a bad output path fails before anything is printed or written.
  check_output_path(input_path, output_path)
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
