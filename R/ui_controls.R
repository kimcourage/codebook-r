operation_choices <- function(additional = FALSE) {
  choices <- c("Set codes to missing" = "set_na", "Reverse code" = "reverse",
    "Convert to factor" = "factor", "Create a composite score" = "composite", "Center" = "center",
    "Standardize (z-score)" = "standardize", "wide \u2192 long" = "long", "long \u2192 wide" = "wide", "Review codebook labels" = "labels"
  )
  if (additional) choices <- c(choices, "Group numbers into intervals" = "binning")
  choices
}

# Existing input contracts are preserved here; layout lives in app_ui.R.
ui_ai_controls <- function() tagList(
  p(class = "hint", "AI reads variable definitions and instructions. Compare them with the original codebook and your data before selecting steps."),
  fluidRow(
    column(12, selectInput("provider", "AI provider", c("OpenAI" = "openai", "Anthropic" = "anthropic", "Google Gemini" = "gemini"))),
    column(12, passwordInput("api_key", "Your API key (never saved)", "")),
    column(12, textInput("model", "Model ID (leave blank for default)", ""))
  ),
  tags$details(tags$summary("Review what will be sent"),
    p(class = "hint", "Your provider receives variable names, data types, descriptions and codebook excerpts. Respondent rows stay on your computer."),
    verbatimTextOutput("payload_preview")),
  div(class = "privacy-box", checkboxGroupInput("consent", NULL, choices = character())),
  actionButton("ai_button", "Read codebook with AI", class = "btn-primary"),
  div(class = "feedback", role = "status", textOutput("ai_status"))
)

ui_operation_editor <- function() tagList(
  selectInput("edit_rule", "Step to edit", choices = c("New step" = "new")),
  p(class = "hint", textOutput("editor_context_status")),
  selectInput("manual_op", "Step type", operation_choices()),
  conditionalPanel("['set_na','reverse','factor'].includes(input.manual_op)",
    selectInput("manual_var", "Variable", choices = character())),
  conditionalPanel("input.manual_op === 'set_na'",
    textInput("manual_codes", "Codes to mark as missing", "", placeholder = "e.g. 9, 99")),
  conditionalPanel("input.manual_op === 'reverse'", fluidRow(
    column(6, numericInput("manual_min", "Scale minimum", 1)), column(6, numericInput("manual_max", "Scale maximum", 5)))),
  conditionalPanel("input.manual_op === 'factor'", p(class = "hint", "Use codebook labels as factor levels. For example, 1 becomes Male and 2 becomes Female. Unlabeled codes keep their original values as level names. The factor is unordered.")),
  conditionalPanel("input.manual_op === 'binning'", ui_binning_controls()),
  conditionalPanel("input.manual_op === 'composite'",
    selectInput("composite_items", "Items to combine", choices = character(), multiple = TRUE),
    fluidRow(column(6, selectInput("composite_method", "Calculation", c("Mean" = "mean", "Sum" = "sum"))),
      column(6, numericInput("composite_min", "Minimum responses", 1, min = 1, step = 1))),
    p(class = "hint", "Only answered items count. Scores with too few responses stay missing. Reverse code any items that need it in an earlier step.")),
  conditionalPanel("['center','standardize'].includes(input.manual_op)",
    selectInput("scale_variable", "Input variable", choices = character()),
    selectInput("scale_scope", "Calculate across", c("Entire dataset" = "all", "By group" = "group", "By person" = "person")),
    conditionalPanel("input.scale_scope !== 'all'",
      selectInput("scale_groups", "Group or person identifiers", choices = character(), multiple = TRUE)),
    selectInput("scale_reference", "Reference values", c("Calculate from all rows" = "all", "Calculate from a subset" = "subset", "Enter manually" = "fixed")),
    conditionalPanel("input.scale_reference === 'subset'",
      selectInput("reference_column", "Variable for selecting reference rows", choices = character()),
      selectInput("reference_values", "Values to include", choices = character(), multiple = TRUE),
      p(class = "hint", "Calculate reference values from the selected rows and apply them to all rows. Grouped calculations use a separate subset within each group.")),
    conditionalPanel("input.scale_reference === 'fixed'",
      numericInput("fixed_center", "Center to subtract", 0),
      conditionalPanel("input.manual_op === 'standardize'", numericInput("fixed_scale", "Standard deviation to divide by", 1, min = 0)),
      p(class = "hint", "These values apply to all rows. You cannot enter separate values for each group.")),
    p(class = "hint", "Centering subtracts the mean. Standardizing also divides by the sample standard deviation. Calculations exclude missing values and give each included row equal weight.")),
  conditionalPanel("['composite','center','standardize','binning'].includes(input.manual_op)",
    textInput("new_variable", "New variable name", "", placeholder = "e.g. wellbeing_mean"),
    p(class = "hint", "The original variables stay intact. Choose a name that is not already in use.")),
  conditionalPanel("['long','wide'].includes(input.manual_op)",
    selectInput("reshape_ids", "ID variables", choices = character(), multiple = TRUE)),
  conditionalPanel("input.manual_op === 'long'",
    selectInput("long_columns", "Repeated measures to stack", choices = character(), multiple = TRUE),
    selectInput("long_layout", "How to read column names", c("One measure" = "single", "Multiple measures with a time suffix" = "multiple")),
    textInput("long_time", "Name for the time column", "occasion"),
    conditionalPanel("input.long_layout === 'single'",
      textInput("long_value", "Name for the measure column", "score"),
      textInput("long_prefix", "Prefix to remove (optional)", "", placeholder = "e.g. score_"),
      p(class = "hint", "Removing score_ from score_pre and score_post gives the time points pre and post.")),
    conditionalPanel("input.long_layout === 'multiple'",
      textInput("long_separator", "Separator between measure and time", "_"),
      p(class = "hint", "Split at the last separator. For example, mood_pre, mood_post, sleep_pre and sleep_post become two columns, mood and sleep.")),
    checkboxInput("long_drop_na", "Drop time points where all measures are missing", FALSE),
    p(class = "hint", "Other columns are retained. The ID variables must uniquely identify each input row.")),
  conditionalPanel("input.manual_op === 'wide'",
    selectInput("wide_time", "Time or repeated category", choices = character()),
    selectInput("wide_values", "Measures to spread across columns", choices = character(), multiple = TRUE),
    textInput("wide_separator", "Separator between measure and time", "_"),
    p(class = "hint", "A score measured at pre and post becomes score_pre and score_post. Duplicate ID and time combinations stop the step. Other columns must be constant within each ID.")),
  conditionalPanel("input.manual_op === 'labels'", p(class = "hint", "Check the labels in the original codebook. To change a definition, edit the codebook and reconnect it.")),
  textInput("manual_reason", "Reason for change", "", placeholder = "e.g. Average three items as specified in the scoring guide"),
  div(class = "editor-actions", actionButton("add_manual", "Save step", class = "btn-primary"),
    conditionalPanel("input.edit_rule !== 'new'", actionButton("delete_rule", "Delete"),
      actionButton("move_rule_up", "Move up"), actionButton("move_rule_down", "Move down"))),
  p(class = "hint", "Editing clears the selection for this step and any steps that depend on it. Reordering clears all selections.")
)
