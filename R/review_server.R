# Evaluated in the Shiny session environment by codebookr_server.
codebookr_review_bindings <- quote({
  review_table <- shiny::reactive({
    shiny::req(dataset(), codebooks())
    codebook_comparison(dataset(), codebooks(), mapping(), decisions())
  })
  invalidate_review <- function() {
    review_revision(review_revision() + 1L)
    base_result(NULL); result(NULL); execution_feedback("")
  }
  output$additional_mode <- shiny::renderText(workspace_mode())
  shiny::outputOptions(output, "additional_mode", suspendWhenHidden = FALSE)
  output$workspace_title <- shiny::renderText(if (workspace_mode() == "additional") "Additional steps" else "Compare the data with your codebook")
  output$workspace_note <- shiny::renderText(if (workspace_mode() == "additional")
    "Build on your initial results. CodebookR reruns the original steps with the additional ones. You can also download the initial results separately." else
    "Check the original definitions against the values in each variable. Review any AI suggestions here and select the steps to apply.")
  output$execution_error <- shiny::renderText(execution_feedback())
  output$mapping_feedback <- shiny::renderText(mapping_feedback())
  output$project_feedback <- shiny::renderText(project_feedback())
  output$coverage <- shiny::renderText({
    if (is.null(dataset()) || is.null(codebooks())) return("Connect both data and codebooks to check each variable.")
    x <- review_table(); m <- mapping()
    sprintf("Matched %d of %s. Flagged for review (%d). Not yet reviewed (%d). Unmatched codebook variables (%d).",
      sum(nzchar(x$codebook_variable)), format_count(nrow(x), "data variable"), sum(x$status == "Needs review"),
      sum(x$decision == "Not reviewed"), sum(!nzchar(m$data_variable)))
  })
  shiny::observe({
    m <- mapping(); old <- shiny::isolate(input$mapping_variable)
    choices <- if (!nrow(m)) character() else stats::setNames(m$codebook_variable, paste0(m$codebook_variable, " \u2192 ", ifelse(nzchar(m$data_variable), m$data_variable, "Unmatched")))
    shiny::updateSelectInput(session, "mapping_variable", choices = choices,
      selected = if (length(old) == 1L && old %in% m$codebook_variable) old else head(m$codebook_variable, 1L))
  })
  shiny::observe({
    m <- mapping(); i <- match(input$mapping_variable, m$codebook_variable)
    chosen <- if (length(i) == 1L && !is.na(i)) m$data_variable[[i]] else ""
    shiny::updateSelectInput(session, "mapping_target", choices = c("Leave unmatched" = "", names(dataset())), selected = chosen)
  })
  output$mapping_suggestion <- shiny::renderText({
    i <- match(input$mapping_variable, mapping()$codebook_variable)
    if (length(i) != 1L || is.na(i)) return("")
    s <- mapping()$suggestion[[i]]
    if (nzchar(s)) paste0("Similar name found in the data: ", s, ". Confirm the meaning before matching it manually.") else "When names differ, CodebookR checks descriptions or uses item order and response codes. It checks for conflicts when multiple definitions match one variable."
  })
  shiny::observeEvent(input$save_mapping, {
    tryCatch({
      shiny::req(dataset(), codebooks())
      m <- mapping(); i <- match(input$mapping_variable, m$codebook_variable); target <- input$mapping_target
      if (length(i) != 1L || is.na(i) || length(target) != 1L || !target %in% c("", names(dataset()))) stop("Select a codebook variable and a data variable to match.", call. = FALSE)
      if (identical(m$data_variable[[i]], target)) return(invisible(NULL))
      m$data_variable[[i]] <- target; mapping(m)
      decisions(data.frame(variable = character(), decision = character(), reason = character()))
      invalidate_review(); undo_state(NULL)
      retained <- rules()[rules()$source != "codebook", , drop = FALSE]
      generated <- codebook_candidates(dataset(), codebooks(), m)
      updated <- append_rule_candidates(retained, generated, dataset())
      set_rules(updated, reset_approval = TRUE); reset_consent()
      mapping_feedback("Match updated. Review the refreshed suggestions and select your steps again.")
    }, error = function(e) mapping_feedback(error_message(e)))
  })
  output$mapping_table <- shiny::renderTable({
    m <- mapping(); names(m) <- c("Codebook variable", "Data variable", "Suggested match"); m
  }, rownames = FALSE)
  shiny::observe({
    d <- dataset(); choices <- if (is.null(d)) character() else names(d)
    old <- shiny::isolate(input$review_variable)
    shiny::updateSelectInput(session, "review_variable", choices = choices,
      selected = if (length(old) == 1L && old %in% choices) old else head(choices, 1L))
  })
  shiny::observe({
    d <- dataset(); choices <- if (is.null(d)) character() else names(d)
    for (id in c("raw_columns", "result_columns")) {
      values <- if (id == "result_columns" && !is.null(current_result())) names(current_result()$applied$data) else choices
      selected <- intersect(shiny::isolate(input[[id]]), values)
      if (!length(selected)) selected <- head(values, 8L)
      if (id == "result_columns") selected <- head(unique(c(setdiff(values, choices), selected)), 10L)
      shiny::updateSelectInput(session, id, choices = values, selected = selected)
    }
  })
  output$raw_sample <- shiny::renderTable({shiny::req(dataset(), input$raw_columns); sample_values(dataset(), head(input$raw_columns, 10L))}, rownames = TRUE)
  output$review_findings <- shiny::renderText({
    x <- review_table(); x <- x[x$variable == input$review_variable, , drop = FALSE]
    if (!nrow(x)) return("")
    description <- if (nzchar(x$label)) paste0(x$label, " \u2014 ") else ""
    paste0(description, if (nzchar(x$findings)) x$findings else "No discrepancies found in these checks.", " ",
      paste0("Review status: ", x$decision, if (nzchar(x$reason)) paste0(" \u2014 ", x$reason) else ""))
  })
  output$review_evidence <- shiny::renderTable({
    shiny::req(codebooks()); r <- mapped_codebook(codebooks(), mapping())$records
    r <- r[r$variable == input$review_variable, c("codebook_variable", "value_code", "value_label", "minimum", "maximum", "note", "source_file", "source_loc", "origin", "quote"), drop = FALSE]
    shown <- data.frame("Code" = r$value_code, "Meaning" = r$value_label,
      "Instructions" = paste(r$note, ifelse(nzchar(r$minimum) | nzchar(r$maximum), paste0("Allowed range: ", r$minimum, " to ", r$maximum), "")),
      "Source" = paste0(r$source_file, " / ", r$source_loc, ifelse(r$origin == "AI", " (AI interpretation)", "")), "Source text" = r$quote, check.names = FALSE)
    head(shown, 100L)
  }, rownames = FALSE)
  output$review_frequency <- shiny::renderTable({shiny::req(dataset(), input$review_variable); value_frequency(dataset(), input$review_variable)}, rownames = FALSE)
  output$review_sample <- shiny::renderTable({
    shiny::req(dataset(), input$review_variable)
    p <- plan_preview(); v <- input$review_variable
    after <- p$data
    if (nrow(after) != nrow(dataset()) || any(selected_rules()$operation %in% c("long", "wide"))) return(sample_values(after, head(names(after), 10L)))
    out <- data.frame("Row" = seq_len(min(12L, nrow(dataset()))), "Before" = head(raw_codes(dataset()[[v]]), 12L), check.names = FALSE)
    if (v %in% names(after)) out$"After" <- head(raw_codes(after[[v]]), 12L)
    for (nm in head(setdiff(names(after), names(dataset())), 4L)) out[[nm]] <- head(raw_codes(after[[nm]]), 12L)
    out
  }, rownames = FALSE)
  shiny::observeEvent(input$review_variable, {
    x <- decisions(); i <- match(input$review_variable, x$variable)
    shiny::updateSelectInput(session, "review_decision", selected = if (length(i) == 1L && !is.na(i)) x$decision[[i]] else "Reviewed")
    shiny::updateTextInput(session, "review_reason", value = if (length(i) == 1L && !is.na(i)) x$reason[[i]] else "")
  })
  shiny::observeEvent(input$save_decision, {
    tryCatch({
      shiny::req(dataset()); v <- input$review_variable
      if (length(v) != 1L || !v %in% names(dataset()) || !input$review_decision %in% c("Reviewed", "Deferred")) stop("Select a variable to review.", call. = FALSE)
      if (!nzchar(trimws(input$review_reason))) stop("Enter a reason for your decision.", call. = FALSE)
      d <- decisions(); d <- d[d$variable != v, , drop = FALSE]
      decisions(rbind(d, data.frame(variable = v, decision = input$review_decision, reason = trimws(input$review_reason))))
      invalidate_review(); rule_feedback("Decision saved. Run the steps again to include it in your results.")
    }, error = function(e) rule_feedback(error_message(e)))
  })
  output$review_overview <- shiny::renderTable({
    x <- review_table()[c("variable", "label", "status", "findings", "decision", "reason")]
    names(x) <- c("Variable", "Description", "Status", "Findings", "Decision", "Reason"); x
  }, rownames = FALSE)
  output$base_status <- shiny::renderText({
    x <- current_base()
    if (is.null(x)) return("Generate the initial results first.")
    sprintf("Initial results contain %s and %s after %s.", format_count(nrow(x$applied$data), "row"),
      format_count(ncol(x$applied$data), "column"), format_count(nrow(x$approved), "step"))
  })
  output$result_sample <- shiny::renderTable({shiny::req(current_result(), input$result_columns); sample_values(current_result()$applied$data, head(input$result_columns, 10L))}, rownames = TRUE)
  output$result_review <- shiny::renderText({
    x <- current_result(); shiny::req(x)
    t <- x$review$comparison
    sprintf("The checks flagged %s after initial processing. The original review lists %d as unreviewed and %d as deferred. Applying steps does not complete the review. Check the codebook for skip patterns and complex scoring instructions.",
      format_count(sum(x$review$after_comparison$status == "Needs review"), "variable"),
      sum(t$decision == "Not reviewed"), sum(t$decision == "Deferred"))
  })
  output$post_review <- shiny::renderTable({
    x <- current_result(); shiny::req(x)
    t <- x$review$after_comparison[c("variable", "n_missing", "undefined_codes", "out_of_range", "findings", "decision")]
    names(t) <- c("Variable", "Missing", "Unlisted values", "Out-of-range values", "Findings", "Decision"); t
  }, rownames = FALSE)
  output$base_controls <- shiny::renderUI({
    if (is.null(current_base())) return(NULL)
    shiny::tagList(if (workspace_mode() == "additional" || is.null(current_result())) shiny::downloadButton("download_base", "Initial results (ZIP)"), shiny::actionButton("start_additional", "Additional steps"), shiny::actionButton("edit_basic", "Back to codebook review"))
  })
  output$download_base <- shiny::downloadHandler(
    filename = function() sprintf("codebookr-basic-%s.zip", format(Sys.Date(), "%Y%m%d")),
    content = function(file) {
      x <- current_base(); shiny::req(x, dataset())
      export_bundle(file, x$applied, x$approved, metadata = variable_metadata(dataset()), source_name = data_name(), import_options = x$import_options, review = x$review)
    }, contentType = "application/zip")
  shiny::observeEvent(input$start_additional, {
    if (is.null(current_base())) {execution_feedback("Run the initial steps first."); return()}
    workspace_mode("additional"); set_rules(rules()); shiny::updateTabsetPanel(session, "main_tabs", selected = "codebook")
  })
  shiny::observeEvent(input$edit_basic, {
    saved <- current_base(); workspace_mode("codebook"); set_rules(rules())
    if (!is.null(saved)) shiny::updateCheckboxGroupInput(session, "approved_rules", selected = saved$approved_keys)
    shiny::updateTabsetPanel(session, "main_tabs", selected = "codebook")
  })
  shiny::observeEvent(input$run_unchanged, {
    shiny::req(dataset(), codebooks())
    if (workspace_mode() != "codebook" || length(approved_keys())) {execution_feedback("Clear all selections to view the data without changes."); return()}
    approved <- normalize_rules(empty_rules())
    x <- list(applied = apply_approved_rules(dataset(), approved), approved = approved,
      source_revision = source_revision(), rule_keys = rule_keys(), approved_keys = character(),
      import_options = loaded_import_options(), review_revision = review_revision(), review = review_context(dataset(), codebooks(), mapping(), decisions(), approved))
    result(x); base_result(x); execution_feedback(""); shiny::updateTabsetPanel(session, "main_tabs", selected = "execute")
  })
  shiny::observeEvent(input$undo_rule, {
    x <- undo_state()
    if (is.null(x)) {rule_feedback("No edits to undo."); return()}
    additional_ids(x$additional_ids); set_rules(x$rules, reset_approval = TRUE); undo_state(NULL)
    rule_feedback("Last edit undone. Select the steps to apply again.")
  })
  shiny::observeEvent(input$load_example, {
    reset_sources()
    files <- function(name) data.frame(name = name, datapath = example_path(name), stringsAsFactors = FALSE)
    tryCatch({
      df <- files("synthetic_survey.csv"); bf <- files("synthetic_codebook.xlsx")
      d <- read_dataset(df$datapath, df$name); cb <- read_codebooks(bf)
      dataset(d); codebooks(cb); input_data_file(df); input_book_files(bf)
      loaded_import_options(normalize_import_options()); data_name(df$name)
      rebuild_rules(); data_feedback("Loaded the sample data and codebook."); book_feedback("Sample codebook loaded.")
    }, error = function(e) data_feedback(error_message(e)))
  })
  output$save_project <- shiny::downloadHandler(
    filename = function() paste0("codebookr-plan-", Sys.Date(), ".json"),
    content = function(file) {
      shiny::req(dataset(), codebooks())
      r <- normalize_codebook_records(codebooks()$records)
      write_project(file, source_manifest(input_data_file(), input_book_files()), loaded_import_options(), rules(), additional_ids(), mapping(), decisions(), r[r$origin == "AI", , drop = FALSE])
    }, contentType = "application/json")
  shiny::observeEvent(input$open_project, {
    tryCatch({
      if (is.null(dataset()) || is.null(codebooks())) stop("Connect your data and codebooks first.", call. = FALSE)
      x <- read_project(input$open_project$datapath[[1]], source_manifest(input_data_file(), input_book_files()), loaded_import_options())
      cb <- codebooks(); records <- normalize_codebook_records(cb$records); cb$records <- records[records$origin != "AI", , drop = FALSE]
      if (!is.null(x$ai_records) && nrow(x$ai_records)) {
        accepted <- validate_ai_definitions(x$ai_records, cb)
        if (nrow(accepted) != nrow(x$ai_records)) stop("Could not verify saved AI definitions against the original text.", call. = FALSE)
        cb$records <- unique(rbind(cb$records, accepted[names(cb$records)]))
      }
      m <- x$mapping
      if (is.null(m)) m <- data.frame(codebook_variable = character(), data_variable = character(), suggestion = character())
      if (is.null(m) || !all(c("codebook_variable", "data_variable", "suggestion") %in% names(m)) || anyNA(m) || anyDuplicated(m$codebook_variable) || any(!m$codebook_variable %in% cb$records$variable) || any(!m$data_variable %in% c("", names(dataset())))) stop("Check the variable matches.", call. = FALSE)
      d <- x$decisions
      if (is.null(d)) d <- data.frame(variable = character(), decision = character(), reason = character())
      if (!all(c("variable", "decision", "reason") %in% names(d)) || anyNA(d) || anyDuplicated(d$variable) || any(!d$variable %in% names(dataset())) || any(!d$decision %in% c("Reviewed", "Deferred")) || any(!nzchar(d$reason))) stop("Check the review decisions.", call. = FALSE)
      codebooks(cb); mapping(initial_mapping(dataset(), cb$records, m)); decisions(d)
      additional_ids(as.integer(x$additional_ids)); workspace_mode("codebook"); undo_state(NULL)
      invalidate_review(); set_rules(x$rules, reset_approval = TRUE); reset_consent()
      project_feedback("Project loaded. Review decisions and additional steps are restored. Select and run the initial steps again.")
    }, error = function(e) project_feedback(paste0("Could not open project. ", error_message(e))))
  })
})
