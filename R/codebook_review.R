# Codebook definitions, explicit variable mapping, local comparison and review context.
normalize_codebook_records <- function(records) {
  defaults <- c(minimum = "", maximum = "", quote = "", origin = "codebook", item_position = "", storage_type = "", unit = "", context_variable = "", context_value = "", context_code = "")
  for (nm in names(defaults)) if (!nm %in% names(records)) records[[nm]] <- rep(defaults[[nm]], nrow(records))
  records[] <- lapply(records, compact_text)
  records
}

initial_mapping <- function(data, records, previous = NULL) {
  vars <- unique(records$variable)
  out <- data.frame(codebook_variable = vars, data_variable = rep("", length(vars)), suggestion = rep("", length(vars)), stringsAsFactors = FALSE)
  data_names <- names(data)
  if (!length(vars)) return(out)
  out$data_variable <- ifelse(vars %in% data_names, vars, "")
  key <- function(x) tolower(gsub("[^[:alnum:]]", "", x))
  name_keys <- key(data_names)
  # Only use item positions when the complete layout and its exact-name anchors agree.
  records <- normalize_codebook_records(records)
  ordered <- unique(records[nzchar(records$item_position), c("variable", "item_position"), drop = FALSE])
  positions <- suppressWarnings(as.integer(ordered$item_position))
  layout <- length(positions) == length(data_names) && !anyNA(positions) &&
    !anyDuplicated(ordered$variable) && setequal(positions, seq_along(data_names))
  if (layout) {
    positioned <- data_names[positions]
    anchors <- ordered$variable %in% data_names
    layout <- sum(anchors) >= max(3L, 0.8 * length(positions)) &&
      all(ordered$variable[anchors] == positioned[anchors])
  }
  wording <- function(x) {
    x <- gsub("\ubcf4\uc720\uc720\ubb34|\ubcf4\uc720\uc5ec\ubd80|\uc5ec\ubd80", "\uc720\ubb34", key(x))
    x <- gsub("\uc2dc\ub3c4\ud589\uc815\uad6c\uc5ed", "\ud589\uc815\uad6c\uc5ed\uc2dc\ub3c4", x, fixed = TRUE)
    sub("^\uc790\ub3d9\ucc28\uc8fc\ucc28\uc7a5\uc18c", "\uc8fc\ucc28\uc7a5\uc18c", x)
  }
  for (i in which(!nzchar(out$data_variable))) {
    v <- vars[[i]]
    same <- data_names[name_keys == key(v)]
    if (length(same) == 1L) {
      out$suggestion[i] <- same
      descriptions <- unique(records$label[records$variable == v & nzchar(records$label)])
      if (tolower(same) == tolower(v) && identical(descriptions, attr(data[[same]], "label", exact = TRUE)) &&
          length(descriptions) == 1L && !same %in% vars && sum(key(vars) == key(v)) == 1L)
        out$data_variable[i] <- same
    }
    j <- match(v, ordered$variable)
    if (!layout || is.na(j)) next
    target <- data_names[positions[j]]
    if (target %in% vars) next
    out$suggestion[i] <- target
    # These variants preserve the item meaning. A different geographic level does not.
    if (wording(v) != wording(target)) next
    defs <- unique(records$value_code[records$variable == v & nzchar(records$value_code)])
    observed <- factor_source_codes(unique(data[[target]]))
    observed <- observed[!is.na(observed)]
    if (length(observed) && length(defs) && all(observed %in% defs)) out$data_variable[i] <- target
  }
  out$suggestion[nzchar(out$data_variable)] <- ""
  if (!is.null(previous)) {
    at <- match(vars, previous$codebook_variable)
    saved <- previous$data_variable[at]
    keep <- !is.na(at) & !is.na(saved) & (saved == "" | saved %in% data_names)
    out$data_variable[keep] <- saved[keep]
  }
  out
}

mapped_codebook <- function(codebooks, mapping) {
  cb <- codebooks; r <- normalize_codebook_records(cb$records)
  r$codebook_variable <- r$variable
  idx <- match(r$variable, mapping$codebook_variable)
  r$variable <- mapping$data_variable[idx]
  contextual <- nzchar(r$context_variable)
  if (any(contextual)) {
    parent <- mapping$data_variable[match(r$context_variable[contextual], mapping$codebook_variable)]
    r$context_variable[contextual] <- ifelse(is.na(parent), "", parent)
  }
  cb$records <- r[!is.na(r$variable) & nzchar(r$variable), , drop = FALSE]
  cb
}

raw_codes <- function(x) {
  if (inherits(x, "haven_labelled")) x <- unclass(x)
  as.character(x)
}

codebook_conflicts <- function(rows) {
  coded <- rows[nzchar(rows$value_code) & nzchar(rows$value_label), , drop = FALSE]
  if (!nrow(coded)) return(character())
  names(Filter(function(x) length(unique(x)) > 1L, split(coded$value_label, coded$value_code)))
}

canonical_codebook_codes <- function(records, data) {
  indices <- which(nzchar(records$value_code))
  by_variable <- split(indices, records$variable[indices])
  for (v in intersect(names(by_variable), names(data))) {
    if ((!is.numeric(data[[v]]) && !isTRUE(attr(data[[v]], "codebookr_numeric", exact = TRUE))) ||
        inherits(data[[v]], c("Date", "POSIXt", "difftime"))) next
    at <- by_variable[[v]]
    numeric_codes <- suppressWarnings(as.numeric(records$value_code[at]))
    valid <- is.finite(numeric_codes)
    records$value_code[at[valid]] <- as.character(numeric_codes[valid])
  }
  records
}

# A raw value label can establish a nonresponse code without an extra codebook file.
native_nonresponse <- function(x) {
  labels <- factor_value_labels(x)
  if (!length(labels)) return(NULL)
  keep <- !is.na(labels) & tolower(trimws(names(labels))) %in% c(
    "don't know", "do not know", "refused", "no response",
    "\ubaa8\ub974\uaca0\uc74c", "\ubaa8\ub974\uaca0\ub2e4", "\uc751\ub2f5\uac70\ubd80", "\uc751\ub2f5 \uac70\ubd80", "\ubb34\uc751\ub2f5")
  values <- labels[keep]
  if (!length(values)) return(NULL)
  values[as.character(unname(values)) %in% raw_codes(unique(x))]
}

native_missing_rows <- function(records, data) {
  rows <- lapply(intersect(unique(records$variable), names(data)), function(v) {
    values <- native_nonresponse(data[[v]])
    if (!length(values)) return(NULL)
    data.frame(variable = v, label = "", value_code = as.character(unname(values)),
      value_label = names(values), note = "", source_file = "Source value labels", source_loc = v)
  })
  found <- do.call(rbind, rows)
  if (is.null(found)) return(records)
  found <- normalize_codebook_records(found)
  found$origin <- "data"
  found$codebook_variable <- ""
  rbind(records, found)
}

response_definitions <- function(rows) {
  unique(rows[nzchar(rows$value_code) & nzchar(rows$value_label), c("value_code", "value_label"), drop = FALSE])
}

raw_label_conflict <- function(x, codes) {
  native <- factor_value_labels(x)
  idx <- match(codes$value_code, as.character(unname(native)))
  any(!is.na(idx) & names(native)[idx] != codes$value_label, na.rm = TRUE)
}

binary_responses <- function(labels) {
  if (length(labels) != 2L) return(FALSE)
  english <- sub("^no[[:space:]]*[(](not applicable|n/a)[)]$", "no", tolower(trimws(labels)))
  if (setequal(english, c("yes", "no"))) return(TRUE)
  labels <- sub("^\uc544\ub2c8\uc624[[:space:]]*[(]\ud574\ub2f9[[:space:]]*\uc5c6\uc74c[)]$", "\uc544\ub2c8\uc624", labels)
  setequal(labels, c("\uc608", "\uc544\ub2c8\uc624"))
}

infer_factor <- function(x, rows, codes, missing_codes) {
  ordinary <- !codes$value_code %in% missing_codes
  binary <- binary_responses(codes$value_label[ordinary])
  types <- unique(rows$storage_type[nzchar(rows$storage_type)])
  if (!(binary || identical(types, "Y")) || any(types %in% c("N", "T")) ||
      anyDuplicated(codes$value_label) || factor_prohibited(rows)) return(FALSE)
  observed <- factor_source_codes(unique(x))
  observed <- observed[!is.na(observed)]
  any(observed %in% codes$value_code[ordinary]) && all(observed %in% codes$value_code)
}

codebook_candidates <- function(data, codebooks, mapping) {
  r <- canonical_codebook_codes(mapped_codebook(codebooks, mapping)$records, data)
  r <- native_missing_rows(r, data)
  variables <- unique(r$variable)
  groups <- split(seq_len(nrow(r)), factor(r$variable, levels = variables))
  eligible <- vapply(groups, function(i) {
    rows <- r[i, , drop = FALSE]
    !length(codebook_conflicts(rows)) && length(unique(rows$label[nzchar(rows$label)])) <= 1L &&
      !raw_label_conflict(data[[rows$variable[1L]]], response_definitions(rows))
  }, logical(1))
  good <- names(groups)[eligible]
  out <- normalize_rules(heuristic_missing_rules(r[r$variable %in% good, , drop = FALSE], data))
  proposed <- lapply(good, function(v) {
    rows <- r[groups[[v]], , drop = FALSE]
    label <- unique(rows$label[nzchar(rows$label)])
    if (!length(label)) label <- ""
    codes <- response_definitions(rows)
    missing_codes <- unlist(lapply(out$values[out$variable == v], split_codes))
    if (!nzchar(label) && all(codes$value_code %in% missing_codes)) return(NULL)
    x <- data[[v]]
    inferred <- nrow(codes) > 0L && infer_factor(x, rows, codes, missing_codes)
    operation <- if (!is.factor(x) && (codebook_requests_factor(rows) || inferred)) "factor" else "labels"
    # Do not attach binary metadata to a labelled amount with undeclared observed values.
    binary <- binary_responses(codes$value_label[!codes$value_code %in% missing_codes])
    if (operation == "labels" && binary && !inferred && inherits(x, "haven_labelled")) {
      codes <- codes[FALSE, , drop = FALSE]
      if (!nzchar(label)) return(NULL)
    }
    if (nrow(codes) && operation == "labels") {
      native <- factor_value_labels(x)
      extra <- !is.na(native) & !as.character(native) %in% codes$value_code
      if (any(extra)) codes <- rbind(codes, data.frame(value_code = as.character(unname(native[extra])),
        value_label = names(native)[extra]))
    }
    p <- list(input = v, output = v, codes = codes$value_code, labels = codes$value_label, label = label)
    reason <- if (operation == "labels") "Apply the variable description and value labels from the codebook." else if (inferred)
      "Convert to a factor based on the item codes and observed responses." else "Use the category names and instructions in the codebook to create a factor."
    candidate <- new_research_rule(operation, p, reason)
    candidate$source <- "codebook"
    candidate$evidence <- paste(unique(paste(rows$source_file, rows$source_loc, sep = " / ")), collapse = "; ")
    candidate
  })
  append_rule_candidates(out, do.call(rbind, proposed), data)
}

codebook_comparison <- function(data, codebooks, mapping, decisions = NULL) {
  r <- canonical_codebook_codes(mapped_codebook(codebooks, mapping)$records, data)
  r <- native_missing_rows(r, data)
  groups <- split(seq_len(nrow(r)), r$variable)
  missing_rules <- heuristic_missing_rules(r, data)
  rows <- lapply(names(data), function(v) {
    defs <- r[groups[[v]], , drop = FALSE]; issues <- character()
    if (!nrow(defs)) issues <- "No matching codebook definition."
    conflicts <- codebook_conflicts(defs)
    category_names <- unique(defs[nzchar(defs$value_code) & nzchar(defs$value_label), c("value_code", "value_label"), drop = FALSE])
    if (codebook_requests_factor(defs) && anyDuplicated(category_names$value_label)) {
      issues <- c(issues, "Different codes share a category name. Give each category a distinct name before converting to a factor.")
    }
    if (length(conflicts)) issues <- c(issues, paste("Conflicting definitions for codes", paste(conflicts, collapse = ", ")))
    descriptions <- unique(defs$label[nzchar(defs$label)])
    if (length(descriptions) > 1L) issues <- c(issues, "Variable descriptions conflict.")
    if (raw_label_conflict(data[[v]], category_names)) issues <- c(issues, "Codebook labels conflict with source value labels.")
    reference <- defs[nzchar(defs$context_variable), , drop = FALSE]
    if (nrow(reference)) {
      parent <- unique(reference$context_variable)
      if (length(parent) == 1L && parent %in% names(data)) {
        a <- factor_source_codes(data[[parent]]); b <- factor_source_codes(data[[v]])
        observed_pairs <- paste(a, b, sep = "/")
        allowed_pairs <- paste(reference$context_value, reference$context_code, sep = "/")
        bad <- sum(!is.na(a) & !is.na(b) & !observed_pairs %in% allowed_pairs)
        if (bad) issues <- c(issues, sprintf("Unlisted province and district combinations (%d).", bad))
      }
    }
    codes <- unique(defs$value_code[nzchar(defs$value_code)])
    missing_codes <- unlist(lapply(missing_rules$values[missing_rules$variable == v], split_codes))
    observed <- factor_source_codes(data[[v]]); valid <- !is.na(observed)
    # A list of missing codes alone is not an exhaustive enumeration of valid codes.
    has_categories <- any(!codes %in% missing_codes)
    unknown <- if (has_categories) unique(observed[valid & !observed %in% codes]) else character()
    if (length(unknown)) issues <- c(issues, sprintf(
      "Unlisted values occur in %d rows. Examples include %s. Check whether the category list is complete.",
      sum(valid & !observed %in% codes), paste(head(unknown, 8L), collapse = ", ")))
    lo <- unique(defs$minimum[nzchar(defs$minimum)]); hi <- unique(defs$maximum[nzchar(defs$maximum)])
    outside <- 0L
    if (length(lo) > 1L || length(hi) > 1L) issues <- c(issues, "The codebook gives conflicting ranges.")
    if (length(lo) == 1L || length(hi) == 1L) {
      lower <- if (length(lo) == 1L) suppressWarnings(as.numeric(lo)) else -Inf
      upper <- if (length(hi) == 1L) suppressWarnings(as.numeric(hi)) else Inf
      if (is.na(lower) || is.na(upper) || lower > upper) issues <- c(issues, "Could not read the bounds as numbers.") else if (!is.numeric(data[[v]]) && !isTRUE(attr(data[[v]], "codebookr_numeric", exact = TRUE))) issues <- c(issues, "The codebook specifies a numeric range for a nonnumeric variable.") else {
        x <- as.numeric(observed); eligible <- !is.na(data[[v]]) & !observed %in% missing_codes
        outside <- sum(eligible & (x < lower | x > upper), na.rm = TRUE)
        if (outside) issues <- c(issues, paste0("Values outside the allowed range (", outside, "). These values will stay unchanged."))
      }
    }
    if (any(grepl("\ubd84\uae30|\uc751\ub2f5.?\ub300\uc0c1|\uac74\ub108|skip|universe|\uc5ed\ubb38\ud56d|reverse|\ucc99\ub3c4|scor", defs$note, ignore.case = TRUE))) issues <- c(issues, "Check the original skip, reverse-coding or scoring instructions for conditions the app cannot verify.")
    state <- if (length(issues)) "Needs review" else "Matched"
    decision <- "Not reviewed"; reason <- ""
    if (!is.null(decisions) && v %in% decisions$variable) {
      d <- decisions[match(v, decisions$variable), , drop = FALSE]; decision <- d$decision; reason <- d$reason
    }
    data.frame(variable = v, codebook_variable = paste(unique(defs$codebook_variable[nzchar(defs$codebook_variable)]), collapse = ", "),
      label = paste(descriptions, collapse = " / "), status = state,
      n_missing = sum(is.na(data[[v]])), undefined_codes = if (has_categories) sum(valid & !observed %in% codes) else NA_integer_,
      out_of_range = outside, findings = paste(unique(issues), collapse = " "),
      decision = decision, reason = reason,
      evidence = paste(unique(paste(defs$source_file, defs$source_loc, sep = " / ")), collapse = "; "), stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

value_frequency <- function(data, variable) {
  if (!variable %in% names(data)) return(data.frame())
  x <- raw_codes(data[[variable]]); x[is.na(x)] <- "(NA)"
  t <- sort(table(x), decreasing = TRUE)
  data.frame("Value" = head(names(t), 25L), "Frequency" = as.integer(head(t, 25L)), check.names = FALSE)
}

sample_values <- function(data, columns = names(data), n = 12L) {
  columns <- intersect(columns, names(data)); out <- head(data[columns], n)
  for (v in names(out)) out[[v]] <- raw_codes(out[[v]])
  out
}

review_context <- function(data, codebooks, mapping, decisions, rules, after_data = data) {
  list(mapping = mapping, definitions = normalize_codebook_records(codebooks$records),
    comparison = codebook_comparison(data, codebooks, mapping, decisions),
    after_comparison = codebook_comparison(after_data, codebooks, mapping, decisions),
    documents = codebooks$summary,
    unlinked_definitions = mapping[!nzchar(mapping$data_variable), , drop = FALSE],
    basic_rule_ids = rules$id)
}

# Quotes must be present in the supplied source, within the stated location.
validate_ai_definitions <- function(definitions, codebooks) {
  if (is.null(definitions) || !nrow(definitions)) return(empty_codebook_records())
  required <- c(names(empty_codebook_records()), "quote")
  if (!all(required %in% names(definitions))) stop("Required fields are missing from the AI definitions.", call. = FALSE)
  out <- normalize_codebook_records(definitions)
  keep <- vapply(seq_len(nrow(out)), function(i) {
    row <- out[i, ]; if (nchar(row$quote) < 8L || nchar(row$quote) > 1000L || !nzchar(row$variable)) return(FALSE)
    source <- codebooks$source_lines
    if (is.null(source) || !nrow(source)) return(FALSE)
    at <- source[source$source_file == row$source_file & source$source_loc == row$source_loc, , drop = FALSE]
    any(vapply(at$text, function(s) grepl(row$quote, s, fixed = TRUE), logical(1)))
  }, logical(1))
  out <- out[keep, , drop = FALSE]; out$origin <- rep("AI", nrow(out))
  out
}
