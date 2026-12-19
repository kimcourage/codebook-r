# Explicit numeric intervals. Blank bounds are unbounded; no expressions are run.
binning_definition <- function(p) {
  bins <- p$bins
  fields <- c("lower", "upper", "lower_closed", "upper_closed", "label")
  if (!is.data.frame(bins) || !all(fields %in% names(bins)) ||
      nrow(bins) < 1L || nrow(bins) > 30L) stop("Define between 1 and 30 intervals.", call. = FALSE)
  if (!is.character(bins$label) || anyNA(bins$label) ||
      any(!nzchar(trimws(bins$label))) || any(grepl("[\r\n\t]", bins$label))) {
    stop("Enter a category name for each interval.", call. = FALSE)
  }
  bins$label <- trimws(bins$label)
  if (anyDuplicated(bins$label)) stop("Duplicate category names. Give each interval a unique name.", call. = FALSE)
  for (nm in c("lower_closed", "upper_closed")) {
    if (!is.logical(bins[[nm]]) || anyNA(bins[[nm]])) stop("Specify whether to include each endpoint.", call. = FALSE)
  }
  bound <- function(x, unlimited) {
    if (!is.character(x) || anyNA(x)) stop("Enter a numeric bound or leave it blank for no limit.", call. = FALSE)
    x <- trimws(x); absent <- !nzchar(x)
    y <- suppressWarnings(as.numeric(x)); y[absent] <- unlimited
    if (any(!absent & !is.finite(y))) stop("Enter a numeric bound or leave it blank for no limit.", call. = FALSE)
    y
  }
  lower <- bound(bins$lower, -Inf); upper <- bound(bins$upper, Inf)
  if (any(lower > upper | (lower == upper & !(bins$lower_closed & bins$upper_closed)))) {
    stop("An interval is empty or its lower bound exceeds its upper bound.", call. = FALSE)
  }
  contains <- function(i, x) (x > lower[i] || (x == lower[i] && bins$lower_closed[i])) &&
    (x < upper[i] || (x == upper[i] && bins$upper_closed[i]))
  if (nrow(bins) > 1L) for (i in seq_len(nrow(bins) - 1L)) for (j in seq.int(i + 1L, nrow(bins))) {
    lo <- max(lower[i], lower[j]); hi <- min(upper[i], upper[j])
    if (lo < hi || (lo == hi && contains(i, lo) && contains(j, lo))) {
      stop(sprintf("Intervals %d and %d overlap. Check the bounds and which endpoints are included.", i, j), call. = FALSE)
    }
  }
  if (!identical(p$outside, "error") && !identical(p$outside, "na")) stop("Choose how to handle values outside the intervals.", call. = FALSE)
  if (!is.logical(p$ordered) || length(p$ordered) != 1L || is.na(p$ordered)) stop("Specify whether the categories are ordered.", call. = FALSE)
  ranges <- vapply(seq_len(nrow(bins)), function(i) {
    a <- if (is.infinite(lower[i])) "" else paste(if (bins$lower_closed[i]) "at least" else "above", format(lower[i], trim = TRUE, digits = 15))
    b <- if (is.infinite(upper[i])) "" else paste(if (bins$upper_closed[i]) "at most" else "below", format(upper[i], trim = TRUE, digits = 15))
    if (!nzchar(a) && !nzchar(b)) "All nonmissing values" else paste(c(a, b)[nzchar(c(a, b))], collapse = " and ")
  }, character(1))
  list(bins = bins, lower = lower, upper = upper, ranges = ranges)
}

binning_result <- function(x, p, enforce = TRUE) {
  definition <- binning_definition(p)
  bins <- definition$bins
  values <- plain_numeric(x, p$input)
  membership <- rep(NA_integer_, length(values))
  for (i in seq_len(nrow(bins))) {
    hit <- !is.na(values) &
      (values > definition$lower[i] | (bins$lower_closed[i] & values == definition$lower[i])) &
      (values < definition$upper[i] | (bins$upper_closed[i] & values == definition$upper[i]))
    membership[hit] <- i
  }
  outside <- !is.na(values) & is.na(membership)
  if (enforce && any(outside) && p$outside == "error") {
    stop(sprintf("Values outside the intervals (%d) include %s. Adjust the intervals or mark these values as missing.",
      sum(outside), paste(head(unique(values[outside]), 5L), collapse = ", ")), call. = FALSE)
  }
  result <- factor(membership, levels = seq_len(nrow(bins)), labels = bins$label, ordered = p$ordered)
  counts <- bins
  counts$range <- definition$ranges
  counts$n <- tabulate(membership, nbins = nrow(bins))
  missing <- sum(is.na(values)); excluded <- sum(outside)
  note <- sprintf("%s to %s (%d intervals). Classified %d rows, with %d already missing and %d outside the intervals%s.",
    p$input, p$output, nrow(bins), sum(!is.na(result)), missing, excluded,
    if (p$outside == "na") " (set to missing in the new variable)" else "")
  list(value = result, missing_before = missing, missing_after = sum(is.na(result)),
    n_affected = sum(!is.na(result)), note = note,
    details = list(input = p$input, output = p$output, bins = counts,
      outside_policy = p$outside, outside_n = excluded, original_missing_n = missing, ordered = p$ordered))
}
