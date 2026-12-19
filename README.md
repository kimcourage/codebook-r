# CodebookR

Prepare survey data for analysis in R using your codebook. CodebookR compares the recorded values with variable descriptions, response codes and missing value definitions. You can inspect each suggestion, preview its effect and choose which steps to run.

The app runs locally in your browser. Your source file stays unchanged. Along with the cleaned data, you get an R script that reproduces your steps and a log of what changed.

## Install and run

Use R 4.2 or later. Run these commands in the R or RStudio console to install the package from GitHub, including its required dependencies.

```r
install.packages("remotes")  # Once
remotes::install_github("kimcourage/codebook-r")
codebookr::run_app()
```

To update, repeat the `install_github()` command.

## Try the sample survey

1. On **Connect files**, choose **Try the sample data and codebook**. Check the variable matches and select **Continue to review**.
2. On **Review and apply**, inspect `gender`. The sample codebook defines 1 as Male, 2 as Female and 9 as No response. Select the step that sets 9 to missing, then select the factor conversion. Check the preview and click **Apply selected steps**.
3. On **Results**, check that the two nonresponses are missing and the remaining values have the expected labels. Choose **Download results (ZIP)**. To keep working with the initial results, choose **Additional steps**.

To save your work, expand **Save or reopen a project** and choose **Save project**. To resume, connect the same files with the same CSV options, then open the saved JSON file. File names and contents must match. Review your steps and select them again before applying them.

## Use your own files

| Input | Supported formats |
| --- | --- |
| Source data | CSV, SPSS (`.sav`), Stata (`.dta`) or RDS containing a data frame |
| One or more codebooks | Excel (`.xlsx`, `.xls`), CSV or PDF with selectable text |

The upload limit is 150 MiB per request. Scanned PDFs require OCR before import. Inspect the import summary and excerpts to check for skipped sections or unrecognized tables.

For a tabular codebook, use a header row with names such as `Variable`, `Description`, `Value`, `Value label` and `Notes`. You can also supply `Minimum`, `Maximum` and `Measurement`. Use a separate row for each response code. You can leave the variable name blank on continuation rows.

The interface is in English. Variable names, labels and quoted evidence retain their source language. CodebookR also recognizes Korean survey headers and supports UTF-8, CP949 and EUC-KR CSV files. Use **CSV import options** to specify additional columns to read as text. Codes with leading zeros and integers with 16 or more digits are read as text automatically.

## Review and prepare variables

| Task | What you can do |
| --- | --- |
| Check the codebook | Match variables, inspect frequencies, identify conflicting definitions and flag values outside the listed codes or permitted range. |
| Handle missing values | Choose which codes to replace with `NA`. Check the evidence for each code before applying it. |
| Apply labels or create factors | Attach variable descriptions and value labels without changing values, or convert response codes to factors using category names. |
| Reverse code | Set the scale endpoints. Handle missing codes outside those bounds first. |
| Create composite scores | Calculate a sum or mean and set the minimum number of answered items. |
| Center or standardize | Use the full dataset, groups or individuals. Estimate reference values from all rows or a subset, or specify fixed values for the full dataset. |
| Reshape repeated measures | Convert between wide and long formats using ID variables, measures and time points. |
| Group numeric values | In **Additional steps**, define intervals, choose which endpoints to include and create a new factor. |
| Preview and review | Check values, labels, missing counts, types and dimensions in step order. Record decisions and reasons for individual variables. |

Applying steps does not resolve every finding. Check the source documents for skip patterns, scoring instructions and any deferred decisions before analysis.

## Download and reproduce results

The ZIP archive includes the following files.

| File | Contents |
| --- | --- |
| `cleaned_data.rds` | Processed data with R attributes. Open it with `readRDS("cleaned_data.rds")`. |
| `preprocessing.R` | Standalone R script that reruns the approved steps on the original data. |
| `approved_rules.csv`, `audit.csv` | Approved steps, supporting evidence, settings and changes. |
| `before_metadata.csv`, `after_metadata.csv` | Variable types, labels and missing counts before and after processing. |
| `variable_mapping.csv`, `codebook_definitions.csv`, `codebook_documents.csv` | Variable matches, extracted definitions, source locations and import limits. |
| `codebook_review.csv`, `codebook_after_review.csv` | Original findings and decisions, followed by checks on the initial results before additional steps. |
| `session_info.txt`, `README.txt` | R and package versions and instructions for rerunning the analysis. |

To reproduce a result, extract the ZIP, open a terminal in that folder and run the script with your original data file.

```sh
Rscript preprocessing.R path/to/original_data.csv reproduced.rds
```

## Optional AI assistance

You can complete the entire workflow without AI. To request help extracting definitions and suggesting steps, install the optional package.

```r
install.packages("ellmer")
```

Open **Read codebook with AI** on the review tab. Select OpenAI, Anthropic or Google Gemini and enter your API key. Expand **Review what will be sent** and check the request before giving consent. Provider fees may apply.

The request includes variable names, data types, descriptions, codebook entries and excerpts. Respondent rows stay on your computer. CodebookR does not save API keys to project files or exports. Check suggestions against the original text before applying them. CodebookR never executes AI-generated code.

## License

[MIT License](LICENSE.md)
