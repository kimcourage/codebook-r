# CodebookR

CodebookR checks survey data against a codebook. Pick a variable to see its description, how often each response occurs and which codes the survey uses for missing values.

Preview the changes in your browser and choose which steps to apply. R processes the data on your computer and leaves the original file unchanged. You can download the cleaned data, a log of what changed and an R script to repeat the same steps.

## Install and run

You'll need R 4.2 or later. In the R or RStudio console, run these commands to install CodebookR and its dependencies, then open the app in your browser.

```r
install.packages("remotes")  # Once
remotes::install_github("kimcourage/codebook-r")
codebookr::run_app()
```

To get the latest version from GitHub, repeat the `install_github()` command.

## Try the sample survey

1. Under *Connect files*, click **Try the sample data and codebook**. Check the variable matches, then click *Continue to review*.
2. Under *Review and apply*, choose `gender`. The survey codes are 1 for Male, 2 for Female and 9 for No response. Select the step that sets 9 to missing, then the one that converts `gender` to a factor. Check the preview and click **Apply selected steps**.
3. In *Results*, rows 3 and 6 should show `NA` for `gender`. The other rows should show Male or Female. Click **Download results (ZIP)** to save the files or *Additional steps* to keep working.

To save your work, expand *Save or reopen a project* and click *Save project*. When you return, connect the same files with the same CSV options, then open the saved JSON file. Both the filenames and the contents must match. Review and select your steps again before applying them.

## Use your own files

| Input | Supported formats |
| --- | --- |
| Source data | CSV, SPSS (`.sav`), Stata (`.dta`) or RDS containing a data frame |
| One or more codebooks | Excel (`.xlsx`, `.xls`), CSV or PDF with selectable text |

The upload limit is 150 MiB per request. If you can't select text in a scanned PDF, run optical character recognition (OCR) before importing it. Open *Codebook import and excerpts* to check for skipped sections or tables the app couldn't read.

For Excel or CSV codebooks, use column names such as `Variable`, `Description`, `Value`, `Value label` and `Notes`. The columns `Minimum`, `Maximum` and `Measurement` are optional. Give each response code its own row. If several rows describe the same variable, you only need to enter its name on the first row.

The interface is in English. CodebookR recognizes Korean survey headers and keeps variable names, labels and excerpts in their original language.

For CSV files, CodebookR supports UTF-8, CP949 and EUC-KR. It reads codes with leading zeros and integers with 16 or more digits as text. Use *CSV import options* to read other columns as text.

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

Before analysis, revisit any decisions you deferred. Check the original codebook for instructions about who should answer each question and how to score the responses. CodebookR can't check every skip pattern or scoring rule.

## Download and reproduce results

Use `cleaned_data.rds` for analysis. To see how many rows each step affected, open `audit.csv`.

| File | Contents |
| --- | --- |
| `cleaned_data.rds` | Processed data with R attributes. Open it with `readRDS("cleaned_data.rds")`. |
| `preprocessing.R` | Standalone R script that reruns the approved steps on the original data. |
| `approved_rules.csv`, `audit.csv` | Approved steps, supporting evidence, settings and changes. |
| `before_metadata.csv`, `after_metadata.csv` | Variable types, labels and missing counts before and after processing. |
| `variable_mapping.csv`, `codebook_definitions.csv`, `codebook_documents.csv` | Variable matches, extracted definitions, source locations and import limits. |
| `codebook_review.csv`, `codebook_after_review.csv` | Original findings and decisions, followed by checks on the initial results before additional steps. |
| `session_info.txt`, `README.txt` | R and package versions and instructions for rerunning the analysis. |

To repeat the same steps, extract the ZIP and open a terminal in the extracted folder. Replace `path/to/original_data.csv` below with the path to your original data file.

```sh
Rscript preprocessing.R path/to/original_data.csv reproduced.rds
```

## Optional AI assistance

CodebookR works without AI. If you want an AI provider to extract definitions from your codebook and suggest steps, install `ellmer`.

```r
install.packages("ellmer")
```

On the *Review and apply* tab, open *Read codebook with AI*. Choose OpenAI, Anthropic or Google Gemini and enter your API key. Your provider may charge for the request.

Before you consent, expand **Review what will be sent**. The request includes variable names, data types, descriptions, codebook entries and excerpts. Respondent rows stay on your computer. CodebookR leaves your API key out of project files and exports.

Compare each suggestion with the original codebook before you apply it. CodebookR never runs AI-generated code.

## License

[MIT License](LICENSE.md)
