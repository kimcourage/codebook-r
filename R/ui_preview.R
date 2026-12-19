# Compare actual preview attributes, not proposed codebook text or sampled values.
preview_label_changes <- function(before, after, variable, limit = 100L) {
  row <- function(item, old, new, status) {
    data.frame("Item" = item, "Before" = old, "After" = new,
               "Change" = status, check.names = FALSE, stringsAsFactors = FALSE)
  }
  if (!variable %in% names(after)) {
    return(list(table = row("Variable", variable, "Variable no longer present", "Reshaped"),
      note = "The selected variable has a different name or is absent after reshaping. Check the column names in the data preview below."))
  }
  description <- function(x) {
    label <- attr(x, "label", exact = TRUE)
    if (length(label) != 1L || is.na(label) || !nzchar(label)) "" else as.character(label)
  }
  labels_by_code <- function(x) {
    labels <- factor_value_labels(x)
    if (!length(labels)) return(stats::setNames(character(), character()))
    codes <- as.character(unname(labels))
    codes[is.na(codes)] <- "NA"
    if (is.double(labels)) {
      tagged <- haven::is_tagged_na(labels)
      codes[tagged] <- paste0("NA(", haven::na_tag(labels[tagged]), ")")
    }
    text <- names(labels)
    if (is.null(text)) text <- rep("Unnamed", length(labels))
    keys <- unique(codes)
    stats::setNames(vapply(keys, function(code) paste(text[codes == code], collapse = ", "), character(1)), keys)
  }
  old <- before[[variable]]; new <- after[[variable]]
  old_description <- description(old); new_description <- description(new)
  rows <- row("Variable description", if (nzchar(old_description)) old_description else "None",
    if (nzchar(new_description)) new_description else "None",
    if (identical(old_description, new_description)) "Unchanged" else "Changed")
  if (is.factor(old) || is.factor(new)) {
    old_type <- paste(class(old), collapse = "/"); new_type <- paste(class(new), collapse = "/")
    rows <- rbind(row("Data type", old_type, new_type,
      if (identical(old_type, new_type)) "Unchanged" else "Changed"), rows)
  }
  old_labels <- labels_by_code(old); new_labels <- labels_by_code(new)
  codes <- union(names(old_labels), names(new_labels))
  note <- ""
  if (!length(codes)) {
    rows <- rbind(rows, row("Value labels", "None", "None", "Unchanged"))
  } else {
    old_text <- unname(old_labels[match(codes, names(old_labels))])
    new_text <- unname(new_labels[match(codes, names(new_labels))])
    added <- is.na(old_text); removed <- is.na(new_text)
    changed <- added | removed | (!added & !removed & old_text != new_text)
    status <- ifelse(added, "Added", ifelse(removed, "Removed", ifelse(changed, "Changed", "Unchanged")))
    old_text[added] <- "None"; new_text[removed] <- "None"
    # Show changed labels first so a large unchanged dictionary cannot hide a change.
    index <- head(order(!changed, seq_along(codes)), limit)
    rows <- rbind(rows, row(paste0("Label for code ", codes[index]),
      old_text[index], new_text[index], status[index]))
    if (length(codes) > limit) note <- sprintf(
      "Showing %d of %d labels, with changes first (%d changed).",
      length(index), length(codes), sum(changed))
  }
  list(table = rows, note = note)
}
