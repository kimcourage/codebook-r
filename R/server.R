# Shiny session state and handlers. Sourced separately for offline server tests.


codebookr_server <- function(input, output, session) {
  dataset <- shiny::reactiveVal(NULL)
  codebooks <- shiny::reactiveVal(NULL)
  rules <- shiny::reactiveVal(empty_rules())
  result <- shiny::reactiveVal(NULL)
  ai_status <- shiny::reactiveVal("")
  data_feedback <- shiny::reactiveVal("")
  book_feedback <- shiny::reactiveVal("")
  rule_feedback <- shiny::reactiveVal("")
  execution_feedback <- shiny::reactiveVal("")
  bin_rows_state <- shiny::reactiveVal(empty_bin_rows())
  loaded_import_options <- shiny::reactiveVal(list())
  data_name <- shiny::reactiveVal("")
  source_revision <- shiny::reactiveVal(0L)
  consent_revision <- shiny::reactiveVal(0L)
  rule_keys <- shiny::reactiveVal(character())
  next_rule_key <- 0L
  mapping <- shiny::reactiveVal(data.frame(codebook_variable = character(), data_variable = character(), suggestion = character()))
  decisions <- shiny::reactiveVal(data.frame(variable = character(), decision = character(), reason = character()))
  base_result <- shiny::reactiveVal(NULL)
  additional_ids <- shiny::reactiveVal(integer())
  workspace_mode <- shiny::reactiveVal("codebook")
  review_revision <- shiny::reactiveVal(0L)
  input_data_file <- shiny::reactiveVal(NULL)
  input_book_files <- shiny::reactiveVal(NULL)
  project_feedback <- shiny::reactiveVal("")
  mapping_feedback <- shiny::reactiveVal("")
  undo_state <- shiny::reactiveVal(NULL)
  current_base <- shiny::reactive({
    x <- base_result()
    if (is.null(x) || !identical(x$source_revision, source_revision()) ||
        !identical(x$review_revision, review_revision())) return(NULL)
    idx <- match(x$approved$id, rules()$id)
    if (anyNA(idx) || !identical(rule_keys()[idx], x$approved_keys)) return(NULL)
    x
  })
  active_rule_ids <- shiny::reactive({
    ids <- rules()$id
    if (workspace_mode() == "additional") ids[ids %in% additional_ids()] else ids[!ids %in% additional_ids()]
  })
  push_undo <- function() undo_state(list(rules = rules(), additional_ids = additional_ids()))

  # Browser updates are asynchronous. Old checkbox values must be invalid on
  # the server immediately, even before the browser receives the reset.
  consent_key <- shiny::reactive(paste0("consent_", consent_revision()))
  reset_consent <- function() {
    ai_status("")
    consent_revision(consent_revision() + 1L)
    shiny::updateCheckboxGroupInput(session, "consent",
      choices = stats::setNames(consent_key(),
        "I have reviewed the request and agree to send it to the selected AI provider."),
      selected = character())
  }

  new_approval_key <- function() {
    next_rule_key <<- next_rule_key + 1L
    paste0("rule_", next_rule_key)
  }

  set_rules <- function(proposed, reset_approval = FALSE) {
    proposed <- normalize_rules(proposed)
    # Core work precedes research additions in the executable plan.
    proposed <- proposed[order(proposed$id %in% additional_ids()), , drop = FALSE]
    previous <- normalize_rules(rules())
    previous_keys <- rule_keys()
    # A new last rule cannot change the inputs of any earlier rule.
    appended <- !reset_approval && nrow(proposed) == nrow(previous) + 1L &&
      !proposed$id[[nrow(proposed)]] %in% previous$id &&
      identical(proposed[seq_len(nrow(previous)), , drop = FALSE], previous)
    if (appended) {
      keys <- c(previous_keys, new_approval_key())
    } else {
      old_contexts <- rule_contexts(previous); new_contexts <- rule_contexts(proposed)
      keys <- vapply(seq_len(nrow(proposed)), function(i) {
        old <- match(proposed$id[[i]], previous$id)
        if (!reset_approval && !is.na(old) &&
            identical(new_contexts[[i]], old_contexts[[old]])) {
          return(previous_keys[[old]])
        }
        new_approval_key()
      }, character(1))
    }
    selected <- intersect(shiny::isolate(input$approved_rules), keys)
    choices <- stats::setNames(keys, vapply(seq_len(nrow(proposed)), function(i) {
      sprintf("%d. %s: %s", proposed$id[[i]], proposed$variable[[i]],
              substr(rule_description(proposed[i, , drop = FALSE]), 1L, 100L))
    }, character(1)))
    additional_ids(intersect(additional_ids(), proposed$id))
    rules(proposed)
    rule_keys(keys)
    result(NULL)
    execution_feedback("")
    rule_feedback("")
    visible <- if (workspace_mode() == "additional") proposed$id %in% additional_ids() else !proposed$id %in% additional_ids()
    shiny::updateCheckboxGroupInput(session, "approved_rules",
                                    choices = choices[visible], selected = intersect(selected, keys[visible]))
    editor <- shiny::isolate(input$edit_rule)
    shiny::updateSelectInput(session, "edit_rule", choices = c("New step" = "new", choices[visible]),
      selected = if (length(editor) == 1L && editor %in% keys[visible]) editor else "new")
  }

  reset_sources <- function() {
    source_revision(source_revision() + 1L)
    base_result(NULL); additional_ids(integer()); workspace_mode("codebook"); undo_state(NULL)
    mapping(data.frame(codebook_variable = character(), data_variable = character(), suggestion = character()))
    decisions(data.frame(variable = character(), decision = character(), reason = character()))
    review_revision(review_revision() + 1L)
    set_rules(empty_rules(), reset_approval = TRUE)
    reset_consent()
  }

  rebuild_rules <- function() {
    d <- dataset()
    cb <- codebooks()
    if (!is.null(d) && !is.null(cb)) mapping(initial_mapping(d, cb$records, mapping()))
    set_rules(if (!is.null(d) && !is.null(cb))
      codebook_candidates(d, cb, initial_mapping(d, cb$records, mapping())) else empty_rules(),
      reset_approval = TRUE)
  }

  approved_keys <- shiny::reactive({
    keys <- rule_keys()
    selected <- keys[keys %in% input$approved_rules & rules()$id %in% active_rule_ids()]
    if (workspace_mode() == "additional") {
      base <- current_base()
      if (is.null(base)) return(character())
      selected <- union(base$approved_keys, selected)
    }
    keys[keys %in% selected]
  })
  current_result <- shiny::reactive({
    x <- result()
    if (is.null(x) || !identical(x$source_revision, source_revision()) ||
        !identical(x$rule_keys, rule_keys()) || !identical(x$review_revision, review_revision()) ||
        !identical(x$approved_keys, approved_keys())) return(NULL)
    x
  })
  selected_rules <- shiny::reactive(rules()[rule_keys() %in% approved_keys(), , drop = FALSE])
  plan_preview <- shiny::reactive({
    d <- dataset()
    if (is.null(d)) return(list(ok = FALSE, error = "", report = data.frame()))
    preview_rules(d, selected_rules())
  })

  editor_context <- shiny::reactive({
    if (is.null(dataset())) return(list(data = NULL, error = "Upload a dataset first."))
    index <- match(input$edit_rule, rule_keys())
    before <- if (length(index) == 1L && !is.na(index)) seq_len(index - 1L) else seq_len(nrow(rules()))
    selected <- before[rule_keys()[before] %in% approved_keys()]
    p <- preview_rules(dataset(), rules()[selected, , drop = FALSE])
    list(data = p$data, error = p$error)
  })
  output$editor_context_status <- shiny::renderText({
    context <- editor_context()
    if (nzchar(context$error)) return(paste("Check the earlier steps.", context$error))
    "Uses the results of earlier selected steps. To see a new variable, select the step that creates it."
  })
  shiny::observe({
    d <- editor_context()$data
    choices <- if (is.null(d)) character() else names(d)
    singles <- c("manual_var", "scale_variable", "reference_column", "wide_time")
    multiples <- c("composite_items", "scale_groups", "reshape_ids", "long_columns", "wide_values")
    for (id in c(singles, multiples)) {
      old <- shiny::isolate(input[[id]])
      selected <- intersect(old, choices)
      if (id %in% singles && !length(selected)) selected <- head(choices, 1L)
      shiny::updateSelectInput(session, id, choices = choices, selected = selected)
    }
  }, priority = 65)
  shiny::observe({
    # An uploaded ID column may have a different value for every row.
    if (!identical(input$scale_reference, "subset")) return()
    d <- editor_context()$data; col <- input$reference_column
    choices <- if (is.null(d) || length(col) != 1L || !col %in% names(d)) character() else
      unique(as.character(d[[col]][!is.na(d[[col]])]))
    shiny::updateSelectizeInput(session, "reference_values", choices = choices, server = TRUE,
      selected = intersect(shiny::isolate(input$reference_values), choices))
  }, priority = 65)

  error_message <- function(e, secret = "") {
    msg <- conditionMessage(e)
    if (nzchar(secret)) msg <- gsub(secret, "[REDACTED]", msg, fixed = TRUE)
    substr(msg, 1L, 450L)
  }
  warn <- function(e, secret = "") {
    shiny::showNotification(error_message(e, secret), type = "error", duration = 12)
  }

  shiny::observeEvent(list(input$data_file, input$csv_encoding, input$csv_character_columns), {
    reset_sources()
    dataset(NULL)
    data_feedback("")
    loaded_import_options(list())
    data_name("")
    shiny::updateSelectInput(session, "manual_var", choices = character())
    input_data_file(input$data_file)
    if (is.null(input$data_file) || !nrow(input$data_file)) return(invisible(NULL))
    tryCatch({
      file <- input$data_file
      options <- normalize_import_options(
        csv_encoding = if (is.null(input$csv_encoding)) "UTF-8" else input$csv_encoding,
        character_columns = if (is.null(input$csv_character_columns)) character() else split_codes(input$csv_character_columns))
      d <- do.call(read_dataset, c(list(path = file$datapath[[1]], original_name = file$name[[1]]), options))
      dataset(d)
      loaded_import_options(options)
      data_name(file$name[[1]])
      shiny::updateSelectInput(session, "manual_var", choices = names(d), selected = names(d)[[1]])
      rebuild_rules()
      data_feedback("Data loaded. Check the variable names, data types and missing value codes.")
      shiny::showNotification(sprintf("Source data (%s, %s)", format_count(nrow(d), "row"), format_count(ncol(d), "column")), type = "message")
    }, error = function(e) {
      dataset(NULL)
      data_feedback(paste0("Could not load data. ", error_message(e)))
      warn(e)
    })
  }, ignoreNULL = FALSE, priority = 100)

  shiny::observeEvent(input$book_files, {
    reset_sources()
    codebooks(NULL)
    book_feedback("")
    input_book_files(input$book_files)
    if (is.null(input$book_files) || !nrow(input$book_files)) return(invisible(NULL))
    tryCatch({
      cb <- read_codebooks(input$book_files)
      codebooks(cb)
      rebuild_rules()
      book_feedback(if (!nrow(cb$records))
        "No variable table found. Review the excerpts, then use AI to read definitions or add steps manually." else
        "Check for missing sections before reviewing the codebook.")
      shiny::showNotification(sprintf("Loaded %s.", format_count(nrow(input$book_files), "codebook")), type = "message")
    }, error = function(e) {
      codebooks(NULL)
      book_feedback(paste0("Could not read the codebook. ", error_message(e)))
      warn(e)
    })
  }, ignoreNULL = FALSE, priority = 100)

  # Consent covers the displayed payload and its destination/model.
  shiny::observeEvent(list(input$provider, input$model), {
    reset_consent()
  }, priority = 100)

  shiny::observeEvent(input$refresh_heuristics, {
    shiny::req(dataset(), codebooks())
    push_undo()
    proposed <- codebook_candidates(dataset(), codebooks(), mapping())
    set_rules(append_rule_candidates(rules(), proposed, dataset()))
    rule_feedback("Added new suggestions. Your existing steps and decisions are unchanged.")
  }, priority = 75)

  shiny::observeEvent(input$edit_rule, {
    key <- input$edit_rule
    index <- match(key, rule_keys())
    if (identical(key, "new")) {
      bin_rows_state(empty_bin_rows())
      shiny::updateSelectInput(session, "bin_outside", selected = "error")
      shiny::updateCheckboxInput(session, "bin_ordered", value = FALSE)
      shiny::updateSelectInput(session, "manual_op", selected = "set_na")
      shiny::updateTextInput(session, "manual_codes", value = "")
      shiny::updateNumericInput(session, "manual_min", value = 1)
      shiny::updateNumericInput(session, "manual_max", value = 5)
      shiny::updateTextInput(session, "manual_reason", value = "")
      shiny::updateTextInput(session, "new_variable", value = "")
    } else if (length(index) == 1L && !is.na(index)) {
      row <- rules()[index, , drop = FALSE]
      shiny::updateSelectInput(session, "manual_var", selected = row$variable[[1]])
      shiny::updateSelectInput(session, "manual_op", selected = row$operation[[1]])
      shiny::updateTextInput(session, "manual_codes", value = row$values[[1]])
      shiny::updateNumericInput(session, "manual_min", value = if (is.na(row$minimum[[1]])) 1 else row$minimum[[1]])
      shiny::updateNumericInput(session, "manual_max", value = if (is.na(row$maximum[[1]])) 5 else row$maximum[[1]])
      shiny::updateTextInput(session, "manual_reason", value = row$reason[[1]])
      p <- rule_parameters(row)
      if (row$operation %in% research_operations) {
        if (!is.null(p$output)) shiny::updateTextInput(session, "new_variable", value = p$output)
        if (row$operation == "binning") {
          bin_rows_state(p$bins)
          shiny::updateCheckboxInput(session, "bin_ordered", value = p$ordered)
        }
        values <- switch(row$operation,
          binning = list(bin_variable = p$input, bin_outside = p$outside),
          composite = list(composite_items = p$inputs, composite_method = p$method),
          center = , standardize = list(scale_variable = p$input, scale_scope = p$scope,
            scale_groups = p$groups, scale_reference = p$reference, reference_column = p$reference_column),
          long = list(reshape_ids = p$ids, long_columns = p$columns, long_layout = p$layout),
          wide = list(reshape_ids = p$ids, wide_time = p$time, wide_values = p$values))
        for (nm in names(values)) shiny::updateSelectInput(session, nm, selected = values[[nm]])
        if (row$operation == "composite") shiny::updateNumericInput(session, "composite_min", value = p$min_valid)
        if (row$operation %in% c("center", "standardize")) {
          if (!is.null(p$center)) shiny::updateNumericInput(session, "fixed_center", value = p$center)
          if (!is.null(p$scale)) shiny::updateNumericInput(session, "fixed_scale", value = p$scale)
          d <- editor_context()$data
          choices <- if (length(p$reference_column) == 1L && p$reference_column %in% names(d)) unique(as.character(d[[p$reference_column]][!is.na(d[[p$reference_column]])])) else character()
          shiny::updateSelectizeInput(session, "reference_values", choices = choices, server = TRUE, selected = p$reference_values)
        }
        if (row$operation == "long") {
          for (nm in c("time", "value", "prefix", "separator")) shiny::updateTextInput(session, paste0("long_", nm), value = p[[nm]])
          shiny::updateCheckboxInput(session, "long_drop_na", value = p$drop_na)
        }
        if (row$operation == "wide") shiny::updateTextInput(session, "wide_separator", value = p$separator)
      }
    }
  }, priority = 60)

  shiny::observeEvent(input$add_manual, {
    shiny::req(dataset())
    tryCatch({
      op <- input$manual_op
      if (op == "binning" && workspace_mode() != "additional") stop("To group values into intervals, open Additional steps on the Results tab.", call. = FALSE)
      if (workspace_mode() == "additional" && is.null(current_base())) stop("Review and rerun the initial steps first.", call. = FALSE)
      if (op == "labels") stop("Check variable matches and the original codebook for label definitions. Skip this suggestion or correct the codebook and reload it.", call. = FALSE)
      candidate <- if (op %in% research_operations) research_rule_from_inputs(input, bin_rows_state()) else data.frame(
        id = 1L, variable = input$manual_var, operation = op,
        values = if (op == "set_na") trimws(input$manual_codes) else "",
        minimum = if (op == "reverse") input$manual_min else NA_real_,
        maximum = if (op == "reverse") input$manual_max else NA_real_,
        reason = input$manual_reason, evidence = "Entered manually",
        confidence = "manual", source = "manual", stringsAsFactors = FALSE
      )
      if (!nzchar(trimws(candidate$reason[[1]]))) stop("Enter a reason for this change.", call. = FALSE)
      context <- editor_context()
      if (op == "factor") candidate <- with_codebook_factor_labels(candidate, dataset(), codebooks(), mapping())
      if (nzchar(context$error)) stop(paste("Fix the earlier steps first.", context$error), call. = FALSE)
      check_rule(candidate, context$data)
      editor <- input$edit_rule
      if (length(editor) == 1L && !identical(editor, "new")) {
        index <- match(editor, rule_keys())
        if (is.na(index) || !rules()$id[[index]] %in% active_rule_ids()) stop("Select the existing step again.", call. = FALSE)
        push_undo()
        updated <- edit_rule_candidate(rules(), match(editor, rule_keys()), candidate, context$data)
        set_rules(updated)
        rule_feedback("Step updated. Select it and any affected steps again, then check the results.")
        return(invisible(NULL))
      }
      updated <- append_rule_candidates(rules(), candidate, context$data)
      if (nrow(updated) == nrow(rules())) {
        rule_feedback("This step already exists.")
        shiny::showNotification("This step already exists.", type = "warning")
      } else {
        push_undo()
        if (workspace_mode() == "additional") additional_ids(union(additional_ids(), setdiff(updated$id, rules()$id)))
        set_rules(updated)
        rule_feedback("Step added. Select it in the list to preview the results.")
        shiny::showNotification("Step added.")
      }
    }, error = function(e) {
      rule_feedback(paste0("Could not save the step. ", error_message(e)))
      warn(e)
    })
  })

  selected_editor_index <- function() {
    index <- match(input$edit_rule, rule_keys())
    if (length(index) != 1L || is.na(index)) stop("Select the existing step again.", call. = FALSE)
    if (!rules()$id[[index]] %in% active_rule_ids()) stop("Select a step from the current stage.", call. = FALSE)
    index
  }
  shiny::observeEvent(input$delete_rule, {
    tryCatch({
      index <- selected_editor_index()
      push_undo()
      set_rules(rules()[-index, , drop = FALSE])
      rule_feedback("Step deleted. Your source data is unchanged.")
    }, error = function(e) rule_feedback(error_message(e)))
  })
  move_rule <- function(direction) {
    tryCatch({
      index <- selected_editor_index()
      target <- index + direction
      if (target < 1L || target > nrow(rules()) || !rules()$id[[target]] %in% active_rule_ids()) return(invisible(NULL))
      push_undo()
      order <- seq_len(nrow(rules()))
      order[c(index, target)] <- order[c(target, index)]
      set_rules(rules()[order, , drop = FALSE], reset_approval = TRUE)
      rule_feedback("Order updated. Select your steps again and check the results.")
    }, error = function(e) rule_feedback(error_message(e)))
  }
  shiny::observeEvent(input$move_rule_up, move_rule(-1L))
  shiny::observeEvent(input$move_rule_down, move_rule(1L))

  shiny::observeEvent(input$ai_button, {
    shiny::req(dataset(), codebooks())
    if (!identical(as.character(input$consent), consent_key())) {
      ai_status("Review the request and check the consent box.")
      shiny::showNotification("Review the request and check the consent box.",
                       type = "warning", duration = 8)
      return(invisible(NULL))
    }
    if (!nzchar(trimws(input$api_key))) {
      ai_status("Enter your API key.")
      shiny::showNotification("Enter your API key.", type = "warning")
      return(invisible(NULL))
    }
    tryCatch({
      ai_status("Reading the codebook with AI...")
      shiny::withProgress(message = "Reading the codebook with AI...", value = 0, {
        proposed <- propose_ai_rules(dataset(), codebooks(), input$provider,
                                     input$api_key, input$model)
        extracted <- attr(proposed, "definitions")
        rejected <- attr(proposed, "rejected_definitions")
        if (!is.null(extracted) && nrow(extracted)) {
          cb <- codebooks(); extracted <- validate_ai_definitions(extracted, cb)
          cb$records <- unique(rbind(normalize_codebook_records(cb$records), extracted[names(normalize_codebook_records(cb$records))]))
          codebooks(cb); mapping(initial_mapping(dataset(), cb$records, mapping()))
          decisions(data.frame(variable = character(), decision = character(), reason = character()))
          review_revision(review_revision() + 1L); base_result(NULL)
          reset_consent()
        }
        push_undo()
        updated <- append_rule_candidates(rules(), codebook_candidates(dataset(), codebooks(), mapping()), dataset())
        proposed <- with_codebook_factor_labels(proposed, dataset(), codebooks(), mapping())
        updated <- append_rule_candidates(updated, proposed, dataset())
        n_added <- nrow(updated) - nrow(rules())
        if (n_added > 0L) set_rules(updated)
        ai_status(sprintf("AI review complete. Received %s and added %s. Duplicate and invalid suggestions were skipped. Review and approve new steps before applying them.",
                          format_count(nrow(proposed), "suggestion"), format_count(n_added, "new step")))
        if (!is.null(extracted)) ai_status(paste(ai_status(), sprintf("Verified %s and excluded %d without matching source text.", format_count(nrow(extracted), "definition"), if (is.null(rejected)) 0L else rejected)))
        shiny::showNotification(ai_status(), duration = 10)
      })
    }, error = function(e) {
      message <- error_message(e, input$api_key)
      help <- if (grepl("401|authentication|invalid.*key", message, ignore.case = TRUE)) " Check your API key and provider, then try again." else
        if (grepl("429|rate.limit", message, ignore.case = TRUE)) " Check your rate limit and balance, then try again later." else
        if (grepl("404|model.*not", message, ignore.case = TRUE)) " Check which model IDs your provider supports." else
        " Check the request and your connection, then try again."
      ai_status(paste0("AI request failed. ", message, help))
      warn(e, input$api_key)
    })
  })

  output$ai_status <- shiny::renderText(ai_status())
  output$data_feedback <- shiny::renderText(data_feedback())
  output$book_feedback <- shiny::renderText(book_feedback())
  output$rule_feedback <- shiny::renderText(rule_feedback())
  preview_description <- shiny::reactive({
    count <- nrow(selected_rules())
    if (!count) return("Select steps to preview the results.")
    p <- plan_preview()
    if (!p$ok) return(paste0("Fix this issue first. ", p$error))
    sprintf("Preview of selected steps (%d). Apply them below when ready.", count)
  })
  output$preview_status <- shiny::renderText(preview_description())
  output$execution_plan_summary <- shiny::renderText(sub(
    "Apply them below when ready.",
    "Applying these steps confirms your approval.",
    preview_description(), fixed = TRUE))
  shiny::observeEvent(input$go_codebook, {
    if (is.null(dataset()) || is.null(codebooks())) { mapping_feedback("Connect both your data and codebook."); return() }
    workspace_mode("codebook"); set_rules(rules())
    shiny::updateTabsetPanel(session, "main_tabs", selected = "codebook")
  })
  shiny::observeEvent(input$go_plan, shiny::updateTabsetPanel(session, "main_tabs", selected = "codebook"))
  shiny::observeEvent(input$go_execute, shiny::updateTabsetPanel(session, "main_tabs", selected = "execute"))
  output$preview_table <- shiny::renderTable(preview_table_display(plan_preview()),
                                             striped = TRUE, rownames = FALSE)

  output$dataset_status <- shiny::renderText({
    d <- dataset()
    if (is.null(d)) return("Upload a dataset.")
    sprintf("%s (%s, %s)", data_name(), format_count(nrow(d), "row"), format_count(ncol(d), "variable"))
  })
  output$metadata_table <- shiny::renderTable({
    shiny::req(dataset())
    head(metadata_display(dataset()), 120L)
  }, striped = TRUE, hover = TRUE, rownames = FALSE)

  output$book_summary <- shiny::renderTable({
    shiny::req(codebooks())
    x <- codebooks()$summary
    x$recognized <- ifelse(x$recognized, "Detected", "Check manually")
    names(x) <- c("File", "Sheet or section", "Table detection", "Variables", "Findings")
    x
  }, striped = TRUE, rownames = FALSE)
  output$book_excerpts <- shiny::renderText({
    shiny::req(codebooks())
    excerpts <- codebooks()$excerpts
    paste(vapply(names(excerpts), function(nm) paste0("[", nm, "]\n", excerpts[[nm]]), character(1)), collapse = "\n\n")
  })
  output$book_records <- shiny::renderTable({
    shiny::req(codebooks())
    x <- head(codebooks()$records, 35L)
    x <- x[c("variable", "label", "value_code", "value_label", "note", "source_file", "source_loc")]
    names(x) <- c("Variable", "Description", "Code", "Value label", "Notes", "File", "Location")
    x
  }, striped = TRUE, rownames = FALSE)
  output$payload_preview <- shiny::renderText({
    shiny::req(dataset(), codebooks())
    make_ai_request_preview(dataset(), codebooks())
  })
  output$rules_table <- shiny::renderTable({
    r <- rules()
    if (!nrow(r)) return(NULL)
    rule_table_display(r, approved_keys(), rule_keys())
  }, striped = TRUE, rownames = FALSE)

  previously_checked <- character()
  shiny::observeEvent(input$approved_rules, {
    added <- setdiff(input$approved_rules, previously_checked)
    previously_checked <<- input$approved_rules
    if (length(added)) {
      i <- match(tail(added, 1L), rule_keys())
      if (!is.na(i)) {
        target <- rules()$variable[[i]]
        if (rules()$operation[[i]] == "binning") target <- rule_parameters(rules()[i, , drop = FALSE])$input
        if (target %in% names(dataset())) shiny::updateSelectInput(session, "review_variable", selected = target)
      }
    }
    result(NULL) # Prevent stale output after selection changes.
    execution_feedback("")
  }, ignoreNULL = FALSE, priority = 50)

  shiny::observeEvent(input$run_button, {
    shiny::req(dataset())
    tryCatch({
      if (is.null(codebooks())) stop("Connect a codebook first.", call. = FALSE)
      if (workspace_mode() == "additional" && is.null(current_base())) stop("The initial results have changed. Run the initial steps again.", call. = FALSE)
      approved <- selected_rules()
      if (!nrow(approved)) stop("Select at least one step to apply.", call. = FALSE)
      # Apply the displayed row order, independent of stable display IDs.
      applied <- apply_approved_rules(dataset(), approved)
      # Verify generated standalone script can be constructed before marking success.
      make_standalone_script(approved, import_options = loaded_import_options())
      result(list(applied = applied, approved = approved,
                  source_revision = source_revision(), rule_keys = rule_keys(),
                  approved_keys = approved_keys(), import_options = loaded_import_options(),
                  review_revision = review_revision(), review = review_context(dataset(), codebooks(), mapping(), decisions(),
                    approved[!approved$id %in% additional_ids(), , drop = FALSE],
                    after_data = if (workspace_mode() == "additional") current_base()$applied$data else applied$data)))
      if (workspace_mode() == "codebook") base_result(result())
      shiny::updateTabsetPanel(session, "main_tabs", selected = "execute")
      execution_feedback("")
      shiny::showNotification("Approved steps applied.", type = "message")
    }, error = function(e) {
      result(NULL)
      execution_feedback(paste0("Processing stopped. ", error_message(e)))
      warn(e)
    })
  })

  output$run_status <- shiny::renderText({
    x <- current_result()
    if (is.null(x)) return(if (nzchar(execution_feedback())) execution_feedback() else "No results yet. Select steps, check the preview and apply them.")
    sprintf("Applied %s. The result has %s and %s.", format_count(nrow(x$approved), "step"),
            format_count(nrow(x$applied$data), "row"), format_count(ncol(x$applied$data), "column"))
  })
  output$audit_table <- shiny::renderTable({
    shiny::req(current_result())
    x <- current_result()$applied$audit
    x <- x[c("id", "variable", "operation", "n_affected", "missing_before", "missing_after", "rows_before", "rows_after", "note")]
    x$operation <- operation_label(x$operation)
    names(x) <- c("ID", "Variable", "Step", "Rows affected", "Missing before", "Missing after", "Rows before", "Rows after", "Calculation details")
    x
  }, striped = TRUE, rownames = FALSE)
  output$after_metadata <- shiny::renderTable({
    shiny::req(current_result())
    head(metadata_display(current_result()$applied$data), 120L)
  }, striped = TRUE, rownames = FALSE)
  output$download_controls <- shiny::renderUI({
    if (is.null(current_result())) {
      return(shiny::tags$p(class = "hint",
        "Approve and apply your steps to download the ZIP file."))
    }
    shiny::downloadButton("download_bundle", if (workspace_mode() == "additional") "Download with additional steps (ZIP)" else "Download results (ZIP)")
  })
  output$download_bundle <- shiny::downloadHandler(
    filename = function() sprintf("codebookr-results-%s.zip", format(Sys.Date(), "%Y%m%d")),
    content = function(file) {
      x <- current_result(); shiny::req(x, dataset())
      export_bundle(file, x$applied, x$approved,
                    metadata = variable_metadata(dataset()),
                    source_name = data_name(), import_options = x$import_options, review = x$review)
    },
    contentType = "application/zip"
  )
  eval(codebookr_review_bindings, envir = environment())
  eval(codebookr_binning_bindings, envir = environment())
  eval(codebookr_ui_bindings, envir = environment())
}

