# Versioned, structured research operations. Parameters are data, never R code.
research_operations <- c("composite", "center", "standardize", "long", "wide", "labels", "binning")

normalize_rules <- function(rules) {
  if (!"schema_version" %in% names(rules)) rules$schema_version <- rep(1L, nrow(rules))
  if (!"parameters" %in% names(rules)) rules$parameters <- rep("{}", nrow(rules))
  rules
}

encode_parameters <- function(x) {
  # JSON records contain the underlying group codes. Label metadata stays on
  # the dataset; jsonlite cannot safely serialize every labelled vector class.
  json_values <- function(value) {
    if (inherits(value, "haven_labelled")) {
      value <- unclass(value); attributes(value) <- NULL
    } else if (is.data.frame(value)) {
      value[] <- lapply(value, json_values)
    } else if (is.list(value)) value <- lapply(value, json_values)
    value
  }
  as.character(jsonlite::toJSON(json_values(x), auto_unbox = TRUE,
    null = "null", na = "null", digits = NA, dataframe = "rows"))
}

rule_parameters <- function(rule) {
  rule <- normalize_rules(rule)
  if (length(rule$schema_version) != 1L || is.na(rule$schema_version) ||
      !rule$schema_version %in% c(1L, 2L)) stop("Unsupported step format.", call. = FALSE)
  if (!rule$operation[[1]] %in% c(research_operations, "factor")) return(list())
  if (rule$operation[[1]] == "factor" && rule$schema_version == 1L) return(list())
  if (rule$schema_version != 2L) stop("Invalid settings format for this step.", call. = FALSE)
  p <- tryCatch(jsonlite::fromJSON(rule$parameters[[1]], simplifyVector = TRUE), error = function(e) NULL)
  if (!is.list(p)) stop("Could not read the step settings.", call. = FALSE)
  p
}

new_research_rule <- function(operation, parameters, reason, id = 1L) {
  target <- if (operation %in% c("long", "wide")) "Entire dataset" else parameters$output
  data.frame(id = as.integer(id), variable = target, operation = operation, values = "",
    minimum = NA_real_, maximum = NA_real_, reason = reason, evidence = "Entered manually",
    confidence = "manual", source = "manual", schema_version = 2L,
    parameters = encode_parameters(parameters), stringsAsFactors = FALSE)
}

require_text <- function(x, label) {
  if (length(x) != 1L || !is.character(x) || is.na(x) || !nzchar(trimws(x)) || grepl("[\r\n\t]", x)) {
    stop(paste0(label, " is required."), call. = FALSE)
  }
  x
}
require_columns <- function(data, columns, label, empty = FALSE) {
  if (is.null(columns)) columns <- character()
  if (!is.character(columns) || anyNA(columns) || anyDuplicated(columns) ||
      (!empty && !length(columns)) || any(!columns %in% names(data))) {
    stop(paste0(label, " must refer to columns available after earlier steps."), call. = FALSE)
  }
  columns
}
new_column <- function(data, name) {
  require_text(name, "New variable name")
  if (name %in% names(data)) stop(paste0("Variable name already in use: ", name), call. = FALSE)
}
plain_numeric <- function(x, name) {
  if (!is.numeric(x) || is.complex(x) || inherits(x, c("Date", "POSIXt", "difftime"))) {
    stop(paste0(name, " must be numeric."), call. = FALSE)
  }
  values <- as.numeric(x)
  values[is.na(x)] <- NA_real_ # Includes labelled SPSS user missings.
  if (any(!is.na(values) & !is.finite(values))) stop(paste0(name, " contains infinite values."), call. = FALSE)
  values
}
check_keys <- function(data, columns, unique = FALSE) {
  require_columns(data, columns, "ID variables")
  if (any(vapply(data[columns], function(x) any(is.na(x)) || any(trimws(as.character(x)) == "", na.rm = TRUE), logical(1)))) {
    stop("ID or time variables contain missing or blank values.", call. = FALSE)
  }
  if (unique && anyDuplicated(data[columns])) stop("Duplicate ID or ID and time combinations. Resolve duplicates before reshaping. Rows will not be merged automatically.", call. = FALSE)
}

check_reshape_size <- function(rows, columns) {
  if (as.double(rows) * as.double(columns) > 5e6) {
    stop("The reshaped dataset would exceed 5 million cells. Select fewer time points or variables.", call. = FALSE)
  }
}

long_mapping <- function(data, p) {
  columns <- require_columns(data, p$columns, "Repeated measures")
  require_text(p$time, "Time variable name")
  if (identical(p$layout, "single")) {
    require_text(p$value, "Measure name")
    times <- columns
    if (!is.null(p$prefix) && nzchar(p$prefix)) {
      if (any(!startsWith(columns, p$prefix))) stop("All selected variable names must start with the given prefix.", call. = FALSE)
      times <- substring(columns, nchar(p$prefix) + 1L)
    }
    measures <- rep(p$value, length(columns))
  } else if (identical(p$layout, "multiple")) {
    require_text(p$separator, "Name separator")
    pieces <- strsplit(columns, p$separator, fixed = TRUE)
    if (any(lengths(pieces) < 2L)) stop("Could not split variable names into measures and time points. Check the separator.", call. = FALSE)
    times <- vapply(pieces, tail, character(1), n = 1L)
    measures <- vapply(pieces, function(x) paste(head(x, -1L), collapse = p$separator), character(1))
  } else stop("Choose how to split column names for long format.", call. = FALSE)
  if (any(!nzchar(times)) || any(!nzchar(measures))) stop("A measure name or time point is blank.", call. = FALSE)
  mapping <- data.frame(.name = columns, .value = measures, stringsAsFactors = FALSE)
  mapping[[p$time]] <- times
  if (anyDuplicated(mapping[c(".value", p$time)])) stop("Multiple variables map to the same measure and time point.", call. = FALSE)
  reserved <- setdiff(names(data), columns)
  if (p$time %in% c(".name", ".value") || p$time %in% c(reserved, measures) || any(measures %in% reserved)) {
    stop("A reshaped variable name conflicts with an existing variable or the time variable.", call. = FALSE)
  }
  # Combining differently labelled waves would silently change the interpretation.
  for (measure in unique(measures)) {
    attrs <- lapply(data[columns[measures == measure]], function(x) attributes(x)[c("labels", "na_values", "na_range", "label")])
    if (length(attrs) > 1L && !all(vapply(attrs, identical, logical(1), attrs[[1]]))) {
      stop(paste0(measure, " has different value labels or missing value definitions across time points. Align them first."), call. = FALSE)
    }
  }
  mapping
}

check_research_rule <- function(rule, data) {
  p <- rule_parameters(rule); op <- rule$operation[[1]]
  if (op %in% c("composite", "center", "standardize", "binning")) {
    new_column(data, p$output)
    if (!identical(rule$variable[[1]], p$output)) stop("The output variable does not match the step settings.", call. = FALSE)
  }
  if (op == "binning") {
    require_text(p$input, "Numeric variable"); require_columns(data, p$input, "Numeric variable")
    binning_result(data[[p$input]], p)
  } else if (op == "labels") {
    require_text(p$input, "Variable"); require_columns(data, p$input, "Variable")
    if (!identical(rule$variable[[1]], p$input) || !identical(p$output, p$input)) stop("The target variable for these labels does not match.", call. = FALSE)
    x <- data[[p$input]]
    if (!(is.numeric(x) || is.character(x)) || is.complex(x) || inherits(x, c("Date", "POSIXt", "difftime"))) stop("Labels require a numeric or text variable.", call. = FALSE)
    if (length(p$codes) != length(p$labels) || anyNA(p$codes) || anyNA(p$labels) || any(!nzchar(p$labels)) || length(p$codes) > 5000L) stop("Check the value label definitions.", call. = FALSE)
    codes <- if (is.numeric(x)) suppressWarnings(as.numeric(p$codes)) else as.character(p$codes)
    if (anyNA(codes) || anyDuplicated(codes) || (is.numeric(codes) && any(!is.finite(codes)))) stop("Label codes are duplicated or incompatible with the variable type.", call. = FALSE)
    if (length(p$label) != 1L || is.na(p$label)) stop("Check the variable description.", call. = FALSE)
  } else if (op == "composite") {
    cols <- require_columns(data, p$inputs, "Items to combine")
    if (!p$method %in% c("mean", "sum")) stop("Choose sum or mean.", call. = FALSE)
    if (length(p$min_valid) != 1L || !is.numeric(p$min_valid) || !is.finite(p$min_valid) ||
        p$min_valid != floor(p$min_valid) || p$min_valid < 1L || p$min_valid > length(cols)) {
      stop("The minimum number of responses must be between 1 and the number of selected items.", call. = FALSE)
    }
    invisible(lapply(cols, function(nm) plain_numeric(data[[nm]], nm)))
  } else if (op %in% c("center", "standardize")) {
    require_columns(data, p$input, "Input variable"); require_text(p$input, "Input variable")
    plain_numeric(data[[p$input]], p$input)
    if (!p$scope %in% c("all", "group", "person")) stop("Choose the scope of the calculation.", call. = FALSE)
    if (p$scope != "all") check_keys(data, p$groups)
    if (p$scope == "all" && length(p$groups)) stop("Remove grouping variables to calculate across the full dataset.", call. = FALSE)
    if (!p$reference %in% c("all", "subset", "fixed")) stop("Choose how to obtain the reference values.", call. = FALSE)
    if (p$reference == "subset") {
      require_text(p$reference_column, "Variable for selecting reference rows")
      require_columns(data, p$reference_column, "Variable for selecting reference rows")
      if (!length(p$reference_values) || anyNA(p$reference_values)) stop("Select values to include in the reference subset.", call. = FALSE)
    }
    if (p$reference == "fixed") {
      if (p$scope != "all") stop("Manually entered reference values must apply to the entire dataset.", call. = FALSE)
      if (length(p$center) != 1L || !is.numeric(p$center) || !is.finite(p$center)) stop("Enter a valid center value.", call. = FALSE)
      if (op == "standardize" && (length(p$scale) != 1L || !is.numeric(p$scale) || !is.finite(p$scale) || p$scale <= 0)) stop("The standard deviation must be greater than zero.", call. = FALSE)
    }
  } else if (op == "long") {
    check_keys(data, p$ids, unique = TRUE)
    if (length(intersect(p$ids, p$columns))) stop("An ID variable cannot also be a repeated measure.", call. = FALSE)
    if (!is.logical(p$drop_na) || length(p$drop_na) != 1L || is.na(p$drop_na)) stop("Choose how to handle time points with missing values.", call. = FALSE)
    long_mapping(data, p)
  } else if (op == "wide") {
    require_text(p$time, "Time variable"); require_text(p$separator, "Name separator")
    require_columns(data, p$values, "Measures to spread across columns")
    if (anyDuplicated(c(p$ids, p$time, p$values))) stop("Choose distinct variables for IDs, time and measures.", call. = FALSE)
    check_keys(data, c(p$ids, p$time), unique = TRUE)
    require_columns(data, p$ids, "ID variables")
  }
  if (!nrow(data)) stop("No rows to process.", call. = FALSE)
  invisible(TRUE)
}

apply_research_rule <- function(data, rule) {
  check_research_rule(rule, data)
  p <- rule_parameters(rule); op <- rule$operation[[1]]; out <- data
  details <- list(); before <- 0L; note <- ""
  if (op == "binning") {
    binned <- binning_result(data[[p$input]], p)
    out[[p$output]] <- binned$value
    before <- binned$missing_before; after <- binned$missing_after
    affected <- binned$n_affected; details <- binned$details; note <- binned$note
  } else if (op == "labels") {
    x <- data[[p$input]]; before <- sum(is.na(x)); after <- before
    codes <- if (is.numeric(x)) as.numeric(p$codes) else as.character(p$codes)
    labels <- stats::setNames(codes, as.character(p$labels))
    if (inherits(x, "haven_labelled")) {
      if (length(labels)) attr(x, "labels") <- labels
      if (nzchar(p$label)) attr(x, "label") <- p$label
    } else {
      x <- haven::labelled(x, labels = if (length(labels)) labels else NULL,
        label = if (nzchar(p$label)) p$label else attr(x, "label", exact = TRUE))
    }
    out[[p$input]] <- x; affected <- length(x)
    details <- list(codes = p$codes, labels = p$labels, label = p$label)
    note <- sprintf("Kept the original values and applied the variable description and value labels (%d).", length(labels))
  } else if (op == "composite") {
    m <- do.call(cbind, lapply(p$inputs, function(nm) plain_numeric(data[[nm]], nm)))
    valid <- rowSums(!is.na(m)); y <- rowSums(m, na.rm = TRUE)
    if (p$method == "mean") y <- y / pmax(valid, 1L)
    y[valid < p$min_valid] <- NA_real_
    if (any(!is.na(y) & !is.finite(y))) stop("The calculation overflowed. Check the input values.", call. = FALSE)
    out[[p$output]] <- y
    details <- list(valid_item_counts = as.data.frame(table(valid)), min_valid = p$min_valid,
      scored = sum(!is.na(y)), unscored = sum(is.na(y)))
    note <- sprintf("Combined %d items with a minimum of %d responses. Scored %d rows and left %d missing.", length(p$inputs), p$min_valid, sum(!is.na(y)), sum(is.na(y)))
    affected <- sum(!is.na(y)); after <- sum(is.na(y))
  } else if (op %in% c("center", "standardize")) {
    x <- plain_numeric(data[[p$input]], p$input); before <- sum(is.na(x))
    grouping <- if (p$scope == "all") rep(1L, nrow(data)) else as.integer(vctrs::vec_group_id(data[p$groups]))
    reference <- rep(TRUE, nrow(data))
    if (p$reference == "subset") reference <- !is.na(data[[p$reference_column]]) & as.character(data[[p$reference_column]]) %in% as.character(p$reference_values)
    y <- rep(NA_real_, length(x)); stats <- list()
    for (rows in split(seq_along(grouping), grouping)) {
      g <- grouping[[rows[[1]]]]
      ref <- rows[reference[rows] & !is.na(x[rows])]
      if (p$reference == "fixed") { center <- p$center; scale <- if (op == "standardize") p$scale else 1 } else {
        if (!length(ref)) stop(sprintf("Group %d has no valid responses for the reference calculation.", g), call. = FALSE)
        center <- mean(x[ref]); scale <- if (op == "standardize") stats::sd(x[ref]) else 1
        if (!is.finite(center) || !is.finite(scale) || scale <= 0) stop(sprintf("Cannot compute a standard deviation for group %d. At least two valid responses with distinct values are required.", g), call. = FALSE)
      }
      y[rows] <- (x[rows] - center) / scale
      group <- if (p$scope == "all") data.frame(group = "All rows") else data[rows[[1]], p$groups, drop = FALSE]
      names(group) <- paste0("reference_", names(group))
      group$reference_n <- if (p$reference == "fixed") NA_integer_ else length(ref)
      group$center <- center; group$scale <- scale; stats[[length(stats) + 1L]] <- group
    }
    if (any(!is.na(y) & !is.finite(y))) stop("The calculation overflowed. Check the reference values.", call. = FALSE)
    out[[p$output]] <- y; table <- do.call(rbind, stats); rownames(table) <- NULL
    details <- list(reference = p$reference, scope = p$scope, constants = table,
      sd_definition = if (op == "standardize" && p$reference != "fixed") "sample n-1" else "specified or unused")
    note <- paste(vapply(seq_len(min(nrow(table), 6L)), function(i) sprintf("%s (n=%s, center=%g%s)",
      paste(as.character(table[i, seq_len(ncol(table) - 3L), drop = TRUE]), collapse = "/"),
      ifelse(is.na(table$reference_n[[i]]), "entered manually", table$reference_n[[i]]), table$center[[i]],
      if (op == "standardize") sprintf(", SD=%g", table$scale[[i]]) else ""), character(1)), collapse = "; ")
    if (nrow(table) > 6L) note <- paste0(note, ". See the downloaded change log for the remaining reference values.")
    affected <- sum(!is.na(y)); after <- sum(is.na(y))
  } else if (op == "long") {
    mapping <- long_mapping(data, p)
    check_reshape_size(as.double(nrow(data)) * length(unique(mapping[[p$time]])),
      length(setdiff(names(data), p$columns)) + 1L + length(unique(mapping$.value)))
    out <- as.data.frame(tidyr::pivot_longer_spec(data, mapping, names_repair = "check_unique", values_drop_na = p$drop_na))
    check_keys(out, c(p$ids, p$time), unique = TRUE)
    before <- sum(vapply(data[p$columns], function(x) sum(is.na(x)), integer(1)))
    after <- sum(vapply(out[unique(mapping$.value)], function(x) sum(is.na(x)), integer(1)))
    details <- list(mapping = mapping, ids = p$ids, dropped_rows = nrow(data) * length(unique(mapping[[p$time]])) - nrow(out))
    note <- paste0(nrow(data), " rows to ", nrow(out), " rows. Checked ", paste(p$ids, collapse = ", "), " and ", p$time, " combinations. ",
      if (p$drop_na) paste0("Dropped ", details$dropped_rows, " rows where all measures were missing.") else "Kept time points with missing measurements.",
      " Column mapping: ", paste(head(paste0(mapping$.name, " \u2192 ", mapping$.value, " [", mapping[[p$time]], "]"), 8L), collapse = "; "))
    affected <- nrow(out)
  } else {
    ids <- p$ids; time <- p$time; values <- p$values
    groups <- as.integer(vctrs::vec_group_id(data[ids]))
    extra <- setdiff(names(data), c(ids, time, values))
    for (nm in extra) {
      if (nrow(unique(data[c(ids, nm)])) > length(unique(groups))) stop(paste0(nm, " varies within an ID. Include it as a measure or check the ID variables."), call. = FALSE)
    }
    times <- unique(data[[time]])
    check_reshape_size(length(unique(groups)), length(ids) + length(extra) + as.double(length(values)) * length(times))
    mapping <- data.frame(.name = unlist(lapply(values, function(v) paste0(v, p$separator, as.character(times)))),
      .value = rep(values, each = length(times)), stringsAsFactors = FALSE)
    mapping[[time]] <- rep(times, times = length(values))
    if (anyDuplicated(mapping$.name) || any(mapping$.name %in% c(ids, extra))) stop("New column names are duplicated or conflict with existing columns. Change the separator or time values.", call. = FALSE)
    out <- as.data.frame(tidyr::pivot_wider_spec(data[c(ids, time, values)], mapping,
      id_cols = tidyselect::all_of(ids), names_repair = "check_unique"))
    if (length(extra)) {
      constants <- data[!duplicated(groups), c(ids, extra), drop = FALSE]
      idx <- vctrs::vec_match(out[ids], constants[ids])
      out[extra] <- constants[idx, extra, drop = FALSE]
    }
    before <- sum(vapply(data[values], function(x) sum(is.na(x)), integer(1)))
    after <- sum(vapply(out[mapping$.name], function(x) sum(is.na(x)), integer(1)))
    details <- list(mapping = mapping, ids = ids, preserved_columns = extra,
      absent_combinations = nrow(out) * length(times) - nrow(data))
    note <- sprintf("Reshaped %d rows into %d rows with unique ID and time combinations. Filled %d absent combinations with missing values.", nrow(data), nrow(out), details$absent_combinations)
    affected <- nrow(out)
  }
  list(data = out, n_affected = affected, missing_before = before, missing_after = after,
       details = encode_parameters(details), note = note)
}

rule_io <- function(rule) {
  op <- rule$operation[[1]]
  if (!op %in% research_operations) return(list(reads = rule$variable, writes = rule$variable, all = FALSE))
  p <- rule_parameters(rule)
  if (op %in% c("long", "wide")) return(list(reads = character(), writes = character(), all = TRUE))
  if (op == "labels") return(list(reads = p$input, writes = p$input, all = FALSE))
  if (op == "binning") return(list(reads = p$input, writes = p$output, all = FALSE))
  list(reads = if (op == "composite") p$inputs else unique(c(p$input, p$groups,
    if (p$reference == "subset") p$reference_column)), writes = p$output, all = FALSE)
}

rule_contexts <- function(rules) {
  rules <- normalize_rules(rules); signatures <- character(nrow(rules)); ios <- list(); ancestors <- list()
  for (i in seq_len(nrow(rules))) {
    io <- rule_io(rules[i, , drop = FALSE]); prev <- seq_len(i - 1L)
    dependencies <- prev[vapply(prev, function(j) io$all || ios[[j]]$all || length(intersect(io$reads, ios[[j]]$writes)) > 0L, logical(1))]
    ancestors[[i]] <- sort(unique(c(dependencies, unlist(ancestors[dependencies]))))
    signatures[[i]] <- encode_parameters(rules[c(ancestors[[i]], i), , drop = FALSE])
    ios[[i]] <- io
  }
  signatures
}

research_rule_from_inputs <- function(input, bin_rows = empty_bin_rows()) {
  op <- input$manual_op
  p <- switch(op,
    binning = bin_parameters_from_inputs(input, bin_rows),
    composite = list(inputs = as.character(input$composite_items), output = trimws(input$new_variable),
      method = input$composite_method, min_valid = input$composite_min),
    center = , standardize = list(input = input$scale_variable, output = trimws(input$new_variable),
      scope = input$scale_scope, groups = if (identical(input$scale_scope, "all")) character() else as.character(input$scale_groups),
      reference = input$scale_reference, reference_column = input$reference_column,
      reference_values = as.character(input$reference_values), center = input$fixed_center, scale = input$fixed_scale),
    long = list(ids = as.character(input$reshape_ids), columns = as.character(input$long_columns),
      layout = input$long_layout, time = trimws(input$long_time), value = trimws(input$long_value),
      prefix = input$long_prefix, separator = input$long_separator, drop_na = isTRUE(input$long_drop_na)),
    wide = list(ids = as.character(input$reshape_ids), time = input$wide_time,
      values = as.character(input$wide_values), separator = input$wide_separator))
  new_research_rule(op, p, input$manual_reason)
}
