# Expense Data Pipeline

An end to end pipeline for a fictional construction firm's employee card spending: raw bank statements go in, a partitioned analytics datamart comes out.

Built by Mohana Harshita Rangubhotla for CS5200 (Database Management Systems) at Northeastern University.

## How it works

| Step | Program | What it does |
|---|---|---|
| 1 | `01_generate_data.R` | Generates synthetic master data and one messy bank statement CSV per card per month (mixed date formats, odd currency labels, double postings, refunds) |
| 2 | `02_intake_sqlite.R` | Cleans and loads every new file into a 3NF SQLite database, one transaction per file, so concurrent loaders never load a file twice |
| 3 | `03_expense_reports_mongo.R` | Groups transactions into monthly expense reports, allocates billable lines to projects and stores them as documents in MongoDB Atlas |
| 4 | `04_load_datamart_mysql.R` | Builds a star schema on MySQL with partitioned fact tables and summary tables |
| 5 | `05_datamart_report.Rmd` | Validates the datamart and runs the analyses (knitted output: `05_datamart_report.html`) |

## Results

- 1,759 bank files loaded in about 7 seconds, with 119 double postings and 446 refunds flagged rather than deleted
- 28,302 allocated expense lines across 22 projects, with rollup totals matching the detail data exactly
- Partition pruning confirmed with EXPLAIN (only the 2026 partition is read)
- Summary table answers in about 0.17 ms of server time versus about 19 ms for grouping the raw lines

## Running it

1. Copy `.Renviron.example` to `.Renviron` in the project folder and fill in your own MySQL and MongoDB Atlas details.
2. Open `expense-data-pipeline.Rproj` in RStudio and restart R so the variables load.
3. Run programs 01 to 04 in order, then knit `05_datamart_report.Rmd`.

Packages install automatically if missing.

## Tech

R, SQL, SQLite, MongoDB Atlas, MySQL, R Markdown
