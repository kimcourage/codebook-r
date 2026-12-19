# Category names come from codebook definitions or existing value labels.
# Keep the original codes alongside levels for later codebook comparison.
factor_source_codes <- function(x) {
  values <- as.character(x)
  mapping <- attr(x, "codebookr_codes", exact = TRUE)
  if (is.factor(x) && length(mapping)) {
    at <- match(values, names(mapping))
    found <- !is.na(at)
    values[found] <- unname(mapping[at[found]])
  }
  values[is.na(x)] <- NA_character_
  values
}

factor_value_labels <- function(x) {
  mapping <- attr(x, "codebookr_codes", exact = TRUE)
  if (is.factor(x) && length(mapping)) return(mapping)
  attr(x, "labels", exact = TRUE)
}

make_factor_result <- function(x, parameters = list()) {
  values <- factor_source_codes(x)
  numeric_codes <- is.numeric(x) || isTRUE(attr(x, "codebookr_numeric", exact = TRUE))
  existing <- factor_value_labels(x)
  explicit <- !is.null(parameters$codes)
  codes <- if (explicit) parameters$codes else unname(existing)
  labels <- if (explicit) parameters$labels else names(existing)
  if (!explicit && length(existing)) {
    keep <- !is.na(existing)
    codes <- codes[keep]; labels <- labels[keep]
  }
  if (length(codes) != length(labels) || anyNA(codes) || anyNA(labels) ||
      any(!nzchar(trimws(labels))) || length(codes) > 5000L) {
    stop("Check the category codes and names.", call. = FALSE)
  }
  codes <- as.character(codes); labels <- as.character(labels)
  if (numeric_codes && length(codes)) {
    numbers <- suppressWarnings(as.numeric(codes))
    if (any(!is.finite(numbers))) stop("The category codes do not match the numeric data.", call. = FALSE)
    codes <- as.character(numbers)
  }
  if (anyDuplicated(codes)) stop("A code has more than one category name.", call. = FALSE)
  if (explicit && length(existing)) {
    keep <- !is.na(existing)
    extra_codes <- as.character(unname(existing[keep])); extra_labels <- names(existing)[keep]
    if (numeric_codes) extra_codes <- as.character(suppressWarnings(as.numeric(extra_codes)))
    add <- !is.na(extra_codes) & !extra_codes %in% codes
    codes <- c(codes, extra_codes[add]); labels <- c(labels, extra_labels[add])
  }
  observed <- unique(values[!is.na(values)])
  observed <- if (numeric_codes) as.character(sort(as.numeric(observed))) else sort(observed)
  level_codes <- c(codes[codes %in% observed], setdiff(observed, codes))
  at <- match(level_codes, codes)
  level_names <- level_codes
  level_names[!is.na(at)] <- labels[at[!is.na(at)]]
  if (anyDuplicated(level_names)) {
    stop("Different codes share a category name. Use distinct names in the codebook to keep categories separate.", call. = FALSE)
  }
  out <- factor(values, levels = level_codes, labels = level_names, exclude = NA)
  description <- parameters$label
  if (length(description) != 1L || is.na(description) || !nzchar(description)) description <- attr(x, "label", exact = TRUE)
  if (!is.null(description)) attr(out, "label") <- description
  attr(out, "codebookr_codes") <- stats::setNames(level_codes, level_names)
  attr(out, "codebookr_numeric") <- numeric_codes
  unknown <- setdiff(observed, codes)
  note <- if (length(codes)) "Use value labels as factor levels." else
    "No value labels found. Use the observed codes as factor levels."
  if (length(codes) && length(unknown)) note <- paste(note,
    sprintf("Unlabeled codes (%d) keep their original values as factor levels, including %s.", length(unknown), paste(head(unknown, 8L), collapse = ", ")))
  list(value = out, details = list(codes = level_codes, levels = level_names,
    unlabelled_codes = unknown, ordered = FALSE), note = note)
}

with_codebook_factor_labels <- function(rules, data, codebooks, mapping) {
  rules <- normalize_rules(rules)
  if (!nrow(rules) || is.null(codebooks)) return(rules)
  records <- canonical_codebook_codes(mapped_codebook(codebooks, mapping)$records, data)
  for (i in which(rules$operation == "factor")) {
    rows <- records[records$variable == rules$variable[[i]], , drop = FALSE]
    if (!nrow(rows)) next
    if (length(codebook_conflicts(rows))) stop("Resolve conflicting category names in the codebook first.", call. = FALSE)
    description <- unique(rows$label[nzchar(rows$label)])
    if (length(description) > 1L) stop("The codebook gives conflicting variable descriptions.", call. = FALSE)
    labels <- unique(rows[nzchar(rows$value_code) & nzchar(rows$value_label), c("value_code", "value_label"), drop = FALSE])
    rules$schema_version[[i]] <- 2L
    rules$parameters[[i]] <- encode_parameters(list(codes = labels$value_code,
      labels = labels$value_label, label = if (length(description)) description else ""))
    rules$evidence[[i]] <- paste(unique(c(rules$evidence[[i]],
      paste(rows$source_file, rows$source_loc, sep = " / "))), collapse = "; ")
  }
  rules
}

codebook_requests_factor <- function(rows) {
  notes <- paste(rows$note, collapse = " ")
  positive <- grepl("\uba85\ubaa9|\ubc94\uc8fc\ud615|nominal|categorical|\\bfactor\\b", notes, ignore.case = TRUE, perl = TRUE)
  positive && !factor_prohibited(rows)
}

factor_prohibited <- function(rows) {
  notes <- paste(rows$note, collapse = " ")
  grepl("\uc218\uce58\ud615|\uc5f0\uc18d\ud615|numeric|continuous|\ubc94\uc8fc\ud615.{0,8}\uc544\ub2d8|factor.{0,8}\uc544\ub2d8|not.{0,8}(categorical|nominal|factor)", notes, ignore.case = TRUE, perl = TRUE)
}
