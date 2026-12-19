# Create a standalone R script and reproducibility bundle.

make_standalone_script <- function(approved_rules, root = ".", import_options = list()) {
  rules_text <- paste(capture.output(dput(approved_rules)), collapse = "\n")
  import_options <- do.call(normalize_import_options, import_options)
  import_text <- paste(capture.output(dput(import_options)), collapse = "\n")
  c(
    "# Review the steps in approved_rules.csv before rerunning them on the original data.",
    "# Usage: Rscript preprocessing.R original_data.csv [cleaned_data.rds]",
    "# This script runs locally. It never contacts an AI provider or executes AI-generated code.",
    "",
    standalone_definitions(),
    "",
    paste0("approved_rules <- ", rules_text),
    paste0("import_options <- ", import_text),
    "args <- commandArgs(trailingOnly = TRUE)",
    "if (length(args) < 1L) stop('Usage: Rscript preprocessing.R path/to/original_data.csv [output.rds]')",
    "input_path <- args[[1]]",
    "output_path <- if (length(args) >= 2L) args[[2]] else 'cleaned_data.rds'",
    "raw_data <- do.call(read_dataset, c(list(path = input_path), import_options))",
    "result <- apply_approved_rules(raw_data, approved_rules)",
    "saveRDS(result$data, output_path)",
    "audit_path <- paste0(tools::file_path_sans_ext(output_path), '_audit.csv')",
    "write.csv(result$audit, audit_path, row.names = FALSE, fileEncoding = 'UTF-8')",
    "cat('Done:', normalizePath(output_path), '\\n')"
  )
}

export_bundle <- function(path, result, approved_rules, metadata,
                          source_name, root = ".", import_options = list(), review = NULL) {
  if (!requireNamespace("zip", quietly = TRUE)) {
    stop("Run install.packages('zip') first.", call. = FALSE)
  }
  dir <- tempfile("codebookr-export-")
  dir.create(dir, recursive = TRUE)
  on.exit(unlink(dir, recursive = TRUE, force = TRUE), add = TRUE)
  saveRDS(result$data, file.path(dir, "cleaned_data.rds"))
  write.csv(approved_rules, file.path(dir, "approved_rules.csv"),
            row.names = FALSE, na = "", fileEncoding = "UTF-8")
  write.csv(result$audit, file.path(dir, "audit.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(metadata, file.path(dir, "before_metadata.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(variable_metadata(result$data), file.path(dir, "after_metadata.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  writeLines(capture.output(utils::sessionInfo()),
             file.path(dir, "session_info.txt"), useBytes = TRUE)
  writeLines(make_standalone_script(approved_rules, root = root, import_options = import_options),
             file.path(dir, "preprocessing.R"), useBytes = TRUE)
  writeLines(c(
    "CodebookR results",
    paste("Original filename:", basename(source_name)),
    paste("Created (local time):", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
    "",
    "Open the cleaned data in R with readRDS(\"cleaned_data.rds\").",
    "Use this file for analysis. Converting it to CSV can discard variable and value labels.",
    "",
    "What changed",
    "",
    "approved_rules.csv lists the steps you approved, the evidence for each step",
    "and the settings saved as versioned JSON.",
    "audit.csv shows how many rows each step affected and how the missing counts",
    "and dataset dimensions changed. The details column stores information",
    "about each step in JSON, such as reference counts, means and scales",
    "or column mappings for reshaped data.",
    "Compare before_metadata.csv and after_metadata.csv to check types, labels",
    "and missing counts for each variable.",
    "",
    "Repeat the steps on the original data",
    "",
    "Open a terminal in the extracted folder. Replace path/to/original_data.csv",
    "with the path to the original file named above.",
    "",
    "Rscript preprocessing.R path/to/original_data.csv reproduced.rds",
    "",
    "This writes reproduced.rds and reproduced_audit.csv. The standalone script",
    "uses your CSV encoding and text column settings. It recalculates reference",
    "values from the input data and keeps any fixed values you entered.",
    "",
    "If any packages are missing, use install.packages() in R to install them.",
    "The script uses readr, haven, jsonlite, tidyr, vctrs and tidyselect.",
    "See session_info.txt for the R and package versions used for this export.",
    "",
    "The script includes the rules you approved, which may contain reasons and",
    "evidence from AI suggestions. It excludes API keys, full AI responses",
    "and individual survey records."
  ), file.path(dir, "README.txt"), useBytes = TRUE)
  if (!is.null(review)) {
    reports <- c(mapping = "variable_mapping.csv", definitions = "codebook_definitions.csv", comparison = "codebook_review.csv", documents = "codebook_documents.csv", after_comparison = "codebook_after_review.csv")
    for (key in names(reports)) {
      write.csv(review[[key]], file.path(dir, reports[[key]]), row.names = FALSE, na = "", fileEncoding = "UTF-8")
    }
    cat(
      "", "Check the results against the codebook", "",
      "codebook_review.csv lists findings and your decisions for the original data.",
      "codebook_after_review.csv shows which issues remained after the initial",
      "steps. It does not cover changes made under Additional steps.",
      paste("Initial step IDs in approved_rules.csv:",
            if (length(review$basic_rule_ids)) paste(review$basic_rule_ids, collapse = ", ") else "none"),
      "",
      "Use variable_mapping.csv to check which variables matched.",
      "codebook_definitions.csv gives the source location of each definition,",
      "including the meaning of missing value codes. Check codebook_documents.csv",
      "for sections CodebookR could not read. Review those instructions in the",
      "original codebook before you analyze the data.",
      file = file.path(dir, "README.txt"), append = TRUE, sep = "\n")
  }
  files <- list.files(dir, full.names = FALSE)
  zip::zipr(zipfile = path, files = files, root = dir, include_directories = FALSE)
  invisible(path)
}

# Follow only bindings owned by this package. Dependency functions retain their
# explicit pkg:: calls; neither user data nor AI responses are treated as code.
standalone_definitions <- function() {
  owner <- environment(apply_approved_rules)
  pending <- c("read_dataset", "apply_approved_rules")
  seen <- character()
  output <- character()
  while (length(pending)) {
    name <- pending[[1L]]
    pending <- pending[-1L]
    if (name %in% seen || !exists(name, envir = owner, inherits = FALSE)) next
    seen <- c(seen, name)
    value <- get(name, envir = owner, inherits = FALSE)
    if (is.function(value)) {
      pending <- unique(c(pending, codetools::findGlobals(value)))
    }
    output <- c(output, paste0(name, " <- "), deparse(value, width.cutoff = 100L), "")
  }
  output
}
