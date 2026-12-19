testthat::test_that("variable descriptions appear even when every data value stays the same", {
  d <- data.frame(q = c(1, 2))
  rule <- new_research_rule("labels", list(input = "q", output = "q", label = "Life satisfaction",
    codes = character(), labels = character()), "Use the codebook description", 1L)
  p <- preview_rules(d, rule)
  shown <- preview_label_changes(d, p$data, "q")$table
  testthat::expect_equal(raw_codes(p$data$q), raw_codes(d$q))
  testthat::expect_equal(shown[1, ], data.frame("Item" = "Variable description", "Before" = "None",
    "After" = "Life satisfaction", "Change" = "Changed", check.names = FALSE))
  testthat::expect_null(attr(d$q, "label"))
  testthat::expect_equal(attr(apply_approved_rules(d, rule)$data$q, "label"), shown[[3]][[1]])
})

testthat::test_that("label additions, replacements, removals and unchanged labels are distinguished", {
  d <- data.frame(q = haven::labelled(1:4, c(Old = 1, Retained = 2, Deleted = 3), label = "Original description"))
  after <- data.frame(q = haven::labelled(1:4, c(New = 1, Retained = 2, Added = 4), label = "New description"))
  shown <- preview_label_changes(d, after, "q")$table
  testthat::expect_equal(shown[[4]], c("Changed", "Changed", "Removed", "Added", "Unchanged"))
  testthat::expect_equal(shown[[2]], c("Original description", "Old", "Deleted", "None", "Retained"))
  testthat::expect_equal(shown[[3]], c("New description", "New", "None", "Added", "Retained"))
  testthat::expect_true(all(preview_label_changes(after, after, "q")$table[[4]] == "Unchanged"))
  removed <- preview_label_changes(d, data.frame(q = factor(1:4)), "q")$table
  testthat::expect_equal(removed[[4]][grepl("^Label for code ", removed[[1]])], rep("Removed", 3))
})

testthat::test_that("large label lists prioritize actual changes and disclose the display limit", {
  labels <- stats::setNames(1:120, paste0("Description", 1:120))
  d <- data.frame(q = haven::labelled(1:2, labels))
  after <- d; names(labels)[120] <- "Updated description"; attr(after$q, "labels") <- labels
  shown <- preview_label_changes(d, after, "q")
  testthat::expect_equal(nrow(shown$table), 101)
  testthat::expect_equal(shown$table[[1]][2], "Label for code 120")
  testthat::expect_equal(shown$table[[3]][2], "Updated description")
  testthat::expect_match(shown$note, "100 of 120")
  testthat::expect_match(shown$note, "1 changed")
})

testthat::test_that("reshaped variables and tagged missing labels are not misrepresented", {
  d <- data.frame(q = haven::labelled(c(1, haven::tagged_na("a")),
    c(Response = 1, "No response" = haven::tagged_na("a"))))
  shown <- preview_label_changes(d, d, "q")$table
  testthat::expect_true("Label for code NA(a)" %in% shown[[1]])
  moved <- preview_label_changes(d, data.frame(score = c(1, NA)), "q")
  testthat::expect_equal(moved$table[[4]], "Reshaped")
  testthat::expect_match(moved$note, "absent after reshaping", fixed = TRUE)
})

testthat::test_that("label preview follows selection and withholds partial results on errors", {
  f <- server_fixture()
  shiny::testServer(f$server, {
    session$flushReact()
    session$setInputs(load_example = 1L, review_variable = "case_id")
    label_key <- rule_keys()[rules()$variable == "case_id" & rules()$operation == "labels"]
    session$setInputs(approved_rules = label_key)
    testthat::expect_match(output$review_metadata, "Anonymous respondent ID", fixed = TRUE)
    testthat::expect_match(output$review_metadata, "Changed", fixed = TRUE)
    testthat::expect_null(current_result())
    session$setInputs(approved_rules = character())
    testthat::expect_match(output$review_metadata, "Unchanged", fixed = TRUE)
    testthat::expect_false(grepl("Anonymous respondent ID", output$review_metadata, fixed = TRUE))
    session$setInputs(edit_rule = "new", manual_op = "reverse", manual_var = "life_sat",
      manual_min = 1, manual_max = 5, manual_reason = "Check the range error", add_manual = 1L)
    reverse_key <- rule_keys()[rules()$operation == "reverse"]
    session$setInputs(approved_rules = c(label_key, reverse_key))
    testthat::expect_false(plan_preview()$ok)
    testthat::expect_null(review_label_preview()$table)
    testthat::expect_match(output$review_metadata_note, "step errors", fixed = TRUE)
  })
})
