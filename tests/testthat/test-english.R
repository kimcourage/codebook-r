test_that("the interface, sample workflow and exported instructions use English", {
  ui <- codebookr_ui()
  expect_identical(attr(ui, "lang"), "en")
  html <- as.character(ui)
  expect_match(html, "Try the sample data and codebook", fixed = TRUE)
  expect_match(html, "Apply selected steps", fixed = TRUE)
  expect_false(any(grepl("[\uac00-\ud7a3]", html, perl = TRUE)))

  shiny::testServer(codebookr_server, {
    session$flushReact()
    session$setInputs(load_example = 1L, review_variable = "gender")
    expect_match(output$ui_source_summary, "1 codebook connected", fixed = TRUE)
    expect_match(output$review_evidence, "No response", fixed = TRUE)
    session$setInputs(approved_rules = rule_keys(), run_button = 1L)
    expect_match(output$run_status, "8 rows and 5 columns", fixed = TRUE)
    expect_identical(levels(current_result()$applied$data$gender), c("Male", "Female"))
    text <- c(output$coverage, output$review_findings, output$review_metadata,
              output$preview_table, output$result_review, output$audit_table)
    expect_false(any(grepl("[\uac00-\ud7a3]", text, perl = TRUE)))

    folder <- tempfile("english-export-")
    files <- utils::unzip(output$download_bundle, exdir = folder)
    reports <- files[grepl("\\.(R|csv|txt)$", files) & basename(files) != "session_info.txt"]
    expect_true(all(c("codebook_review.csv", "audit.csv", "preprocessing.R") %in% basename(reports)))
    contents <- unlist(lapply(reports, readLines, encoding = "UTF-8"))
    expect_false(any(grepl("[\uac00-\ud7a3]", contents, perl = TRUE)))
  })
})

test_that("English survey headers and response labels retain their source wording", {
  rows <- rbind(c("Variable name", "Variable description", "Response code", "Response label", "Unit"),
                c("q", "Enrolled", "1", "Yes", "person"),
                c("", "", "2", "No (not applicable)", ""))
  book <- parse_tabular_codebook(rows, "survey.csv")
  expect_identical(book$records$unit[1], "person")
  d <- data.frame(q = haven::labelled(c(1, 2, 9), c("Refused" = 9)))
  r <- codebook_candidates(d, book, initial_mapping(d, book$records))
  expect_identical(r$operation, c("set_na", "factor"))
  expect_identical(r$values[1], "9")
  expect_identical(as.character(apply_approved_rules(d, r)$data$q), c("Yes", "No (not applicable)", NA))
})

test_that("legacy review decisions reopen in English without translating user notes", {
  f <- server_fixture()
  shiny::testServer(f$server, {
    load_fixture(session, f)
    path <- tempfile(fileext = ".json")
    past <- data.frame(variable = c("gender", "income"), decision = c("확인함", "보류"),
                       reason = c("원문 확인", "Check this manually"))
    write_project(path, source_manifest(f$data_a, f$book_a), loaded_import_options(),
                  rules(), integer(), mapping(), past, NULL)
    session$setInputs(open_project = data.frame(datapath = path, name = "saved.json"))
    expect_match(output$project_feedback, "Project loaded", fixed = TRUE)
    expect_identical(decisions()$decision, c("Reviewed", "Deferred"))
    expect_identical(decisions()$reason, past$reason)
    expect_length(approved_keys(), 0)
  })
})
