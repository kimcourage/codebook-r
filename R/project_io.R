# Portable local plan files contain definitions and decisions, never credentials or raw rows.
source_manifest <- function(data_file, book_files) {
  file_row <- function(file, kind) {
    if (is.null(file) || !nrow(file)) return(NULL)
    data.frame(kind = kind, name = basename(file$name), checksum = unname(tools::md5sum(file$datapath)), stringsAsFactors = FALSE)
  }
  rbind(file_row(data_file, "data"), file_row(book_files, "codebook"))
}

write_project <- function(path, manifest, options, rules, additional_ids, mapping, decisions, ai_records) {
  doc <- list(format = "CodebookR-plan", version = 1L, sources = manifest,
    import_options = options, rules = normalize_rules(rules), additional_ids = additional_ids,
    mapping = mapping, decisions = decisions, ai_records = ai_records)
  writeLines(jsonlite::toJSON(doc, auto_unbox = TRUE, dataframe = "rows", na = "null", null = "null", digits = NA, pretty = TRUE), path, useBytes = TRUE)
}

read_project <- function(path, manifest, options) {
  if (file.info(path)$size > 20 * 1024^2) stop("Project files must be 20 MiB or smaller.", call. = FALSE)
  x <- jsonlite::fromJSON(path, simplifyDataFrame = TRUE)
  if (!identical(x$format, "CodebookR-plan") || !identical(x$version, 1L)) stop("Unsupported project file.", call. = FALSE)
  signature <- function(m) {
    if (!is.data.frame(m) || !all(c("kind", "name", "checksum") %in% names(m)) || anyNA(m)) return("")
    paste(sort(paste(m$kind, m$name, m$checksum, sep = "|")), collapse = "\n")
  }
  if (!nzchar(signature(manifest)) || !identical(signature(x$sources), signature(manifest))) stop("Connect the original data and codebooks first. Both filenames and file contents must match the saved project.", call. = FALSE)
  restored_options <- do.call(normalize_import_options, x$import_options)
  if (!identical(restored_options, do.call(normalize_import_options, options))) stop("CSV import options differ. Use the same encoding and text columns as the saved project.", call. = FALSE)
  if (is.list(x$rules) && !length(x$rules)) x$rules <- normalize_rules(empty_rules())
  if (!is.data.frame(x$rules) || !all(names(empty_rules()) %in% names(x$rules)) || anyDuplicated(x$rules$id) || anyNA(x$rules$id) || any(x$rules$id < 1)) stop("Invalid step list in the project file.", call. = FALSE)
  for (nm in c("values", "reason", "evidence", "confidence", "source")) x$rules[[nm]][is.na(x$rules[[nm]])] <- ""
  x$rules$minimum <- as.numeric(x$rules$minimum)
  x$rules$maximum <- as.numeric(x$rules$maximum)
  x$rules <- normalize_rules(x$rules)
  if (any(!x$rules$operation %in% c("set_na", "reverse", "factor", research_operations))) stop("The project contains an unsupported step.", call. = FALSE)
  invisible(lapply(seq_len(nrow(x$rules)), function(i) rule_parameters(x$rules[i, , drop = FALSE])))
  if (is.null(x$additional_ids)) x$additional_ids <- integer()
  if (anyNA(x$additional_ids) || any(!x$additional_ids %in% x$rules$id)) stop("Could not identify the additional steps.", call. = FALSE)
  for (nm in c("mapping", "decisions", "ai_records")) {
    if (is.list(x[[nm]]) && !length(x[[nm]])) x[[nm]] <- NULL
    if (!is.null(x[[nm]]) && !is.data.frame(x[[nm]])) stop("Invalid review information in the project file.", call. = FALSE)
  }
  # Older v1 projects stored localized decision labels. Leave free text intact.
  if (is.character(x$decisions$decision)) {
    x$decisions$decision[x$decisions$decision == "\ud655\uc778\ud568"] <- "Reviewed"
    x$decisions$decision[x$decisions$decision == "\ubcf4\ub958"] <- "Deferred"
  }
  legacy_target <- x$rules$operation %in% c("long", "wide") & x$rules$variable %in% "\uc790\ub8cc \uc804\uccb4"
  x$rules$variable[legacy_target] <- "Entire dataset"
  x
}
