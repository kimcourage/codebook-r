empty_bin_rows <- function(n = 3L) data.frame(lower = rep("", n), upper = rep("", n),
  lower_closed = rep(TRUE, n), upper_closed = rep(FALSE, n), label = rep("", n), stringsAsFactors = FALSE)

bin_rows_from_inputs <- function(input, fallback) {
  rows <- fallback
  for (i in seq_len(nrow(rows))) for (nm in names(rows)) {
    value <- input[[paste0("bin_", nm, "_", i)]]
    if (!is.null(value)) rows[[nm]][i] <- value
  }
  rows
}

bin_parameters_from_inputs <- function(input, rows) list(input = input$bin_variable,
  output = trimws(input$new_variable), bins = bin_rows_from_inputs(input, rows),
  outside = input$bin_outside, ordered = isTRUE(input$bin_ordered))

ui_binning_controls <- function() tagList(
  selectInput("bin_variable", "Numeric variable to group", choices = character()),
  p(class = "hint", "Name each category and set its bounds. Leave a bound blank to extend the interval in that direction."),
  uiOutput("bin_rows"),
  div(class = "editor-actions", actionButton("bin_add", "Add interval"), actionButton("bin_remove", "Remove last interval")),
  checkboxInput("bin_ordered", "Order factor levels from top to bottom", FALSE),
  selectInput("bin_outside", "Values outside all intervals", c("Stop for review" = "error", "Set to missing in the new variable" = "na")),
  p(class = "hint", "Missing values stay missing in the new variable. Each category needs a unique name."),
  h4("Expected counts by interval"), tableOutput("bin_preview"),
  p(class = "hint", role = "status", textOutput("bin_preview_note"))
)

codebookr_binning_bindings <- quote({
  output$bin_rows <- shiny::renderUI({
    rows <- bin_rows_state()
    tagList(lapply(seq_len(nrow(rows)), function(i) {
      id <- function(nm) paste0("bin_", nm, "_", i)
      tags$fieldset(class = "bin-range", tags$legend(paste("Interval", i)),
        textInput(id("label"), paste("Interval", i, "Category name"), rows$label[i]),
        fluidRow(column(6, textInput(id("lower"), paste("Interval", i, "Lower bound"), rows$lower[i], placeholder = "No limit"),
          checkboxInput(id("lower_closed"), paste("Interval", i, "Include lower bound"), rows$lower_closed[i])),
          column(6, textInput(id("upper"), paste("Interval", i, "Upper bound"), rows$upper[i], placeholder = "No limit"),
          checkboxInput(id("upper_closed"), paste("Interval", i, "Include upper bound"), rows$upper_closed[i]))))
    }))
  })
  shiny::observeEvent(input$bin_add, {
    rows <- bin_rows_from_inputs(input, bin_rows_state())
    if (nrow(rows) < 30L) bin_rows_state(rbind(rows, empty_bin_rows(1L)))
    else shiny::showNotification("You can define up to 30 intervals.", type = "warning")
  })
  shiny::observeEvent(input$bin_remove, {
    rows <- bin_rows_from_inputs(input, bin_rows_state())
    if (nrow(rows) > 1L) bin_rows_state(head(rows, -1L))
  })
  shiny::observe({
    d <- editor_context()$data
    choices <- names(d)[vapply(d, function(x) is.numeric(x) && !is.complex(x) && !inherits(x, c("Date", "POSIXt", "difftime")), logical(1))]
    selected <- intersect(shiny::isolate(input$bin_variable), choices)
    if (!length(selected)) selected <- head(choices, 1L)
    shiny::updateSelectInput(session, "bin_variable", choices = choices, selected = selected)
  }, priority = 65)
  shiny::observe({
    choices <- operation_choices(workspace_mode() == "additional")
    selected <- shiny::isolate(input$manual_op)
    if (length(selected) != 1L || !selected %in% unname(choices)) selected <- "set_na"
    shiny::updateSelectInput(session, "manual_op", choices = choices, selected = selected)
  }, priority = 70)
  bin_preview <- shiny::reactive({
    shiny::req(identical(input$manual_op, "binning"))
    tryCatch({
      context <- editor_context()
      if (nzchar(context$error)) stop(context$error, call. = FALSE)
      p <- bin_parameters_from_inputs(input, bin_rows_state())
      require_text(p$input, "Numeric variable"); require_columns(context$data, p$input, "Numeric variable")
      if (length(p$output) != 1L || !nzchar(p$output)) p$output <- "New variable"
      step <- binning_result(context$data[[p$input]], p, enforce = FALSE)
      list(step = step, error = "")
    }, error = function(e) list(step = NULL, error = conditionMessage(e)))
  })
  output$bin_preview <- shiny::renderTable({
    x <- bin_preview(); if (is.null(x$step)) return(NULL)
    b <- x$step$details$bins
    data.frame("Category name" = b$label, "Interval" = b$range, "Count" = b$n, check.names = FALSE)
  }, rownames = FALSE)
  output$bin_preview_note <- shiny::renderText({
    x <- bin_preview(); if (nzchar(x$error)) return(x$error)
    d <- x$step$details
    paste0(sprintf("%d already missing and %d outside the intervals.", d$original_missing_n, d$outside_n),
      if (d$outside_n > 0L && d$outside_policy == "error") " Adjust the intervals or change how to handle values outside them before saving or applying this step." else
      if (d$outside_n > 0L) " Values outside the intervals will be missing in the new variable." else "")
  })
})
