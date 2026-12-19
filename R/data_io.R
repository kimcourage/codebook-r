# Data I/O and metadata. No API requests are performed by this module.

normalize_import_options <- function(csv_encoding = "UTF-8", character_columns = character()) {
  if (!csv_encoding %in% c("UTF-8", "CP949", "EUC-KR")) {
    stop("Choose UTF-8, CP949 or EUC-KR for the CSV encoding.", call. = FALSE)
  }
  character_columns <- unique(trimws(as.character(character_columns)))
  list(csv_encoding = csv_encoding, character_columns = character_columns[nzchar(character_columns)])
}

csv_file_encoding <- function(path, requested) {
  if (!file.exists(path)) stop("File not found.", call. = FALSE)
  if (requested != "UTF-8") return(requested)
  stream <- file(path, open = "rb")
  on.exit(close(stream))
  repeat {
    lines <- readLines(stream, n = 2048L, warn = FALSE, encoding = "bytes")
    if (!length(lines)) return("UTF-8")
    if (!all(validUTF8(lines))) {
      if (anyNA(iconv(lines, from = "CP949", to = "UTF-8", sub = NA))) {
        stop("Check the CSV encoding.", call. = FALSE)
      }
      return("CP949")
    }
  }
}

read_dataset <- function(path, original_name = basename(path), csv_encoding = "UTF-8",
                         character_columns = character()) {
  if (!file.exists(path)) stop("Data file not found.", call. = FALSE)
  options <- normalize_import_options(csv_encoding, character_columns)
  ext <- tolower(tools::file_ext(original_name))
  read_csv_safely <- function() {
    # Read strings first: guessing a sample can turn late mixed values into NA,
    # and numeric conversion can irreversibly round long identifiers.
    raw <- readr::read_csv(path, col_types = readr::cols(.default = readr::col_character()),
      locale = readr::locale(encoding = csv_file_encoding(path, options$csv_encoding)), name_repair = "minimal",
      show_col_types = FALSE, progress = FALSE)
    problems <- readr::problems(raw)
    if (nrow(problems)) stop(sprintf(
      "CSV parsing errors (%d). Check the quotes, column count and encoding, then import the file again.",
      nrow(problems)), call. = FALSE)
    if (anyNA(names(raw)) || any(!nzchar(names(raw))) || anyDuplicated(names(raw))) {
      stop("Some variable names are blank or duplicated. Correct them in the source file.", call. = FALSE)
    }
    valid_column <- function(x) all(validUTF8(unique(x[!is.na(x)])))
    if (!valid_column(names(raw)) || !all(vapply(raw, valid_column, logical(1)))) {
      stop("Could not decode Korean text in the CSV. Choose CP949 or EUC-KR in the import options.", call. = FALSE)
    }
    absent <- setdiff(options$character_columns, names(raw))
    if (length(absent)) stop(paste("These text columns were not found in the data file:", paste(absent, collapse = ", ")),
                            call. = FALSE)
    protected <- names(raw)[vapply(raw, function(x) any(
      grepl("^[+-]?0[0-9]+$|^[+-]?[0-9]{16,}$", unique(x)), na.rm = TRUE), logical(1))]
    spec <- readr::cols(.default = readr::col_guess())
    for (nm in union(protected, options$character_columns)) spec$cols[[nm]] <- readr::col_character()
    as.data.frame(readr::type_convert(raw, col_types = spec,
      locale = readr::locale(encoding = "UTF-8")))
  }
  data <- switch(
    ext,
    csv = read_csv_safely(),
    sav = as.data.frame(haven::read_sav(path, user_na = TRUE, .name_repair = "minimal")),
    dta = as.data.frame(haven::read_dta(path, .name_repair = "minimal")),
    rds = readRDS(path),
    stop(sprintf("Unsupported data format (.%s).", ext), call. = FALSE)
  )
  if (!is.data.frame(data)) stop("The RDS file must contain a data frame.", call. = FALSE)
  data <- as.data.frame(data)  # Avoid by-reference semantics from e.g. data.table RDS.
  if (!ncol(data)) stop("The dataset has no columns.", call. = FALSE)
  nms <- names(data)
  if (anyNA(nms) || any(!nzchar(nms)) || anyDuplicated(nms)) {
    stop("Some variable names are blank or duplicated. Correct them in the source file.", call. = FALSE)
  }
  unsupported <- nms[vapply(data, function(x) !is.atomic(x) || !is.null(dim(x)), logical(1))]
  if (length(unsupported)) stop(paste("Unsupported list or matrix columns:",
                                      paste(unsupported, collapse = ", ")), call. = FALSE)
  data
}

variable_metadata <- function(data) {
  stopifnot(is.data.frame(data))
  if (!ncol(data)) return(data.frame())
  n <- nrow(data)
  do.call(rbind, lapply(names(data), function(nm) {
    x <- data[[nm]]
    lab <- attr(x, "label", exact = TRUE)
    if (is.null(lab) || length(lab) != 1L) lab <- ""
    labels <- factor_value_labels(x)
    value_labels <- if (length(labels)) paste(head(paste0(unname(labels), "=", names(labels)), 20L), collapse = "; ") else ""
    if (length(labels) > 20L) value_labels <- paste0(value_labels, " ... (", length(labels), " total)")
    user_missing <- c(attr(x, "na_values", exact = TRUE), attr(x, "na_range", exact = TRUE))
    data.frame(
      variable = nm,
      class = paste(class(x), collapse = "/"),
      label = as.character(lab),
      value_labels = value_labels,
      declared_missing = paste(user_missing, collapse = ", "),
      n_missing = sum(is.na(x)),
      pct_missing = if (n) round(100 * mean(is.na(x)), 1) else 0,
      stringsAsFactors = FALSE
    )
  }))
}

metadata_display <- function(data) {
  x <- variable_metadata(data)
  names(x) <- c("Variable", "Data type", "Variable description", "Value labels (first 20)", "User-defined missing values", "Missing", "Missing (%)")
  x
}

# Safe metadata for the LLM: no row-level records and no respondent values.
metadata_for_ai <- function(data, max_variables = 200L) {
  meta <- variable_metadata(data)
  meta <- head(meta[c("variable", "class", "label")], max_variables)
  meta[] <- lapply(meta, function(x) substr(as.character(x), 1L, 200L))
  meta
}
