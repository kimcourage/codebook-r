# Read-only presentation bindings. Never change approvals, source data or results here.
format_count <- function(n, noun) {
  paste(format(n, big.mark = ",", scientific = FALSE), if (n == 1L) noun else paste0(noun, "s"))
}

codebookr_ui_bindings <- quote({
  review_label_preview <- shiny::reactive({
    shiny::req(dataset(), input$review_variable)
    shiny::req(input$review_variable %in% names(dataset()))
    preview <- plan_preview()
    if (nzchar(preview$error)) return(list(table = NULL,
      note = "Fix the step errors to preview changes to the variable description and value labels."))
    preview_label_changes(dataset(), preview$data, input$review_variable)
  })
  output$review_metadata <- shiny::renderTable(review_label_preview()$table, rownames = FALSE)
  output$review_metadata_note <- shiny::renderText(review_label_preview()$note)
  ui_ready <- shiny::reactive(!is.null(dataset()) && !is.null(codebooks()))
  ui_flag <- function(value) if (isTRUE(value)) "yes" else "no"
  output$ui_has_data <- shiny::renderText(ui_flag(!is.null(dataset())))
  output$ui_has_books <- shiny::renderText(ui_flag(!is.null(codebooks())))
  output$ui_ready <- shiny::renderText(ui_flag(ui_ready()))
  output$ui_has_result <- shiny::renderText(ui_flag(!is.null(current_result())))
  output$ui_has_base <- shiny::renderText(ui_flag(!is.null(current_base())))
  output$ui_has_rules <- shiny::renderText(ui_flag(length(active_rule_ids()) > 0L))
  output$ui_has_selection <- shiny::renderText(ui_flag(length(approved_keys()) > 0L))
  for (id in c("ui_has_data", "ui_has_books", "ui_ready", "ui_has_result", "ui_has_base",
               "ui_has_rules", "ui_has_selection")) {
    shiny::outputOptions(output, id, suspendWhenHidden = FALSE)
  }
  output$ui_source_summary <- shiny::renderText({
    d <- dataset(); cb <- codebooks()
    source <- if (is.null(d)) "No data connected" else
      sprintf("%s (%s, %s)", data_name(), format_count(nrow(d), "row"), format_count(ncol(d), "variable"))
    book <- if (is.null(cb)) "No codebook connected" else paste(format_count(nrow(input_book_files()), "codebook"), "connected")
    paste(source, book, sep = "  /  ")
  })
  output$ui_connection_hint <- shiny::renderText({
    if (is.null(dataset()) && is.null(codebooks())) "Choose a dataset and a codebook, or try the sample files."
    else if (is.null(dataset())) "Codebook connected. Choose a data file."
    else if (is.null(codebooks())) "Data connected. Choose a codebook."
    else "Your data and codebook are ready."
  })
  output$ui_selection_summary <- shiny::renderText({
    visible <- active_rule_ids()
    selected <- sum(selected_rules()$id %in% visible)
    if (workspace_mode() == "additional") {
      sprintf("%d of %s selected. Includes %s.", selected, format_count(length(visible), "additional step"),
        format_count(sum(!selected_rules()$id %in% visible), "initial step"))
    } else sprintf("%d of %s selected", selected, format_count(length(visible), "step"))
  })
})
