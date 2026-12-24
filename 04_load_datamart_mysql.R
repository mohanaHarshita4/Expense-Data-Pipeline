# CS5200 Practicum II
# Program 4: datamart load
# Author: Mohana Harshita Rangubhotla
# Merges dimension data from SQLite and allocated expense lines from MongoDB
# into a star schema on Aiven MySQL, then rebuilds the summary fact tables


# Setup ----

rm(list = ls())

pkgs <- c("DBI", "RSQLite", "RMySQL", "mongolite")
for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p, repos = "https://cloud.r-project.org")
}
library(DBI)
library(RSQLite)
library(RMySQL)
library(mongolite)

sqlite_path <- file.path("data", "expenses.db")

mysql_cfg <- list(host = Sys.getenv("MYSQL_HOST"),
                  port = as.integer(Sys.getenv("MYSQL_PORT")),
                  user = "avnadmin", password = Sys.getenv("MYSQL_PASSWORD"),
                  dbname = "defaultdb")

atlas_url <- Sys.getenv("ATLAS_URL")
mongo_db <- "erasmus"
mongo_coll <- "expense_reports"

# TRUE drops every datamart table first, only needed while changing the schema
drop_tables <- FALSE
batch_size <- 500


# Helpers ----

# small helpers for building multi row inserts, Aiven wants single quotes
esc <- function(x) gsub("'", "''", x, fixed = TRUE)
q <- function(x) ifelse(is.na(x), "NULL", paste0("'", esc(x), "'"))
date_key <- function(d) as.integer(paste0(substr(d, 1, 4), substr(d, 6, 7), substr(d, 9, 10)))
month_key <- function(d) as.integer(paste0(substr(d, 1, 4), substr(d, 6, 7)))


# Star schema ----

create_schema <- function(con) {
  if (drop_tables) {
    for (t in c("fact_project_month", "fact_category_period", "fact_expense_line",
                "dim_date", "dim_month", "dim_employee", "dim_project", "dim_client",
                "dim_category")) {
      dbExecute(con, paste("DROP TABLE IF EXISTS", t))
    }
  }
  
  ddl <- c(
    "CREATE TABLE IF NOT EXISTS dim_date (
       date_key INT PRIMARY KEY,
       full_date DATE NOT NULL,
       yr SMALLINT NOT NULL,
       qtr TINYINT NOT NULL,
       mon TINYINT NOT NULL,
       day_of_month TINYINT NOT NULL,
       day_of_week TINYINT NOT NULL,
       is_weekend TINYINT NOT NULL)",
    "CREATE TABLE IF NOT EXISTS dim_month (
       month_key INT PRIMARY KEY,
       yr SMALLINT NOT NULL,
       qtr TINYINT NOT NULL,
       mon TINYINT NOT NULL,
       month_name CHAR(3) NOT NULL,
       INDEX idx_month_yq (yr, qtr))",
    "CREATE TABLE IF NOT EXISTS dim_employee (
       employee_id VARCHAR(10) PRIMARY KEY,
       employee_name VARCHAR(80) NOT NULL,
       title VARCHAR(40),
       approver_id VARCHAR(10),
       INDEX idx_emp_approver (approver_id))",
    "CREATE TABLE IF NOT EXISTS dim_client (
       client_id VARCHAR(10) PRIMARY KEY,
       client_name VARCHAR(80) NOT NULL,
       country VARCHAR(40),
       home_currency CHAR(3),
       INDEX idx_client_name (client_name))",
    "CREATE TABLE IF NOT EXISTS dim_project (
       project_id VARCHAR(10) PRIMARY KEY,
       client_id VARCHAR(10) NOT NULL,
       project_name VARCHAR(80),
       budget_usd DECIMAL(12,2),
       start_date DATE,
       end_date DATE,
       INDEX idx_project_client (client_id))",
    "CREATE TABLE IF NOT EXISTS dim_category (
       subcategory_id INT PRIMARY KEY,
       category VARCHAR(40) NOT NULL,
       subcategory VARCHAR(40) NOT NULL,
       INDEX idx_category (category))",
    
    # detail fact, one row per transaction per project it was charged to
    # partitioned by year on date_key; MySQL requires the partition column in
    # every unique key, so it is part of the primary key, and partitioned
    # InnoDB tables cannot have foreign keys, so the ETL keeps the keys valid
    "CREATE TABLE IF NOT EXISTS fact_expense_line (
       txn_id INT NOT NULL,
       project_id VARCHAR(10) NOT NULL,
       date_key INT NOT NULL,
       month_key INT NOT NULL,
       employee_id VARCHAR(10) NOT NULL,
       client_id VARCHAR(10) NOT NULL,
       subcategory_id INT NOT NULL,
       currency_code CHAR(3) NOT NULL,
       report_status VARCHAR(10) NOT NULL,
       is_refund TINYINT NOT NULL,
       alloc_pct DECIMAL(5,2) NOT NULL,
       amount_local DECIMAL(14,2) NOT NULL,
       amount_usd DECIMAL(12,2) NOT NULL,
       PRIMARY KEY (txn_id, project_id, date_key),
       INDEX idx_line_client_proj_month (client_id, project_id, month_key),
       INDEX idx_line_subcat_month (subcategory_id, month_key),
       INDEX idx_line_employee_date (employee_id, date_key))
     PARTITION BY RANGE (date_key) (
       PARTITION p2025 VALUES LESS THAN (20260101),
       PARTITION p2026 VALUES LESS THAN (20270101),
       PARTITION pmax VALUES LESS THAN MAXVALUE)",
    
    # one big table for the dashboard: category totals and averages per client
    # per project, already rolled up to month, quarter and year so a dashboard
    # reads rows directly instead of grouping 30k lines; qtr and mon are 0 on
    # the coarser rows since primary key columns cannot be NULL
    "CREATE TABLE IF NOT EXISTS fact_category_period (
       period_type VARCHAR(7) NOT NULL,
       yr SMALLINT NOT NULL,
       qtr TINYINT NOT NULL,
       mon TINYINT NOT NULL,
       client_id VARCHAR(10) NOT NULL,
       client_name VARCHAR(80) NOT NULL,
       project_id VARCHAR(10) NOT NULL,
       project_name VARCHAR(80),
       category VARCHAR(40) NOT NULL,
       n_lines INT NOT NULL,
       total_usd DECIMAL(14,2) NOT NULL,
       avg_usd DECIMAL(12,2),
       refunds_usd DECIMAL(12,2) NOT NULL,
       PRIMARY KEY (period_type, yr, qtr, mon, client_id, project_id, category),
       INDEX idx_period_category (period_type, category, yr, qtr),
       INDEX idx_period_client (period_type, client_id, yr),
       INDEX idx_period_project (period_type, project_id, yr, mon))
     PARTITION BY RANGE (yr) (
       PARTITION p2025 VALUES LESS THAN (2026),
       PARTITION p2026 VALUES LESS THAN (2027),
       PARTITION pmax VALUES LESS THAN MAXVALUE)",
    
    # project budget burn per month with a running total; not partitioned
    # since it has only a few hundred rows (one per project per month)
    "CREATE TABLE IF NOT EXISTS fact_project_month (
       project_id VARCHAR(10) NOT NULL,
       month_key INT NOT NULL,
       yr SMALLINT NOT NULL,
       client_id VARCHAR(10) NOT NULL,
       spent_usd DECIMAL(12,2) NOT NULL,
       cum_spent_usd DECIMAL(14,2) NOT NULL,
       budget_usd DECIMAL(12,2),
       pct_budget_used DECIMAL(7,2),
       PRIMARY KEY (project_id, month_key),
       INDEX idx_pm_client (client_id, month_key))"
  )
  for (s in ddl) dbExecute(con, s)
}


# Batch inserts ----

# sends tuples in batches; suffix is an optional ON DUPLICATE KEY clause
batch_insert <- function(con, table, cols, tuples, suffix = "") {
  if (length(tuples) == 0) return(invisible(0))
  for (b in split(seq_along(tuples), ceiling(seq_along(tuples) / batch_size))) {
    dbExecute(con, paste0("INSERT INTO ", table, " (", paste(cols, collapse = ", "),
                          ") VALUES ", paste(tuples[b], collapse = ","), " ", suffix))
  }
  invisible(length(tuples))
}

upsert_clause <- function(cols) {
  paste("ON DUPLICATE KEY UPDATE",
        paste0(cols, " = VALUES(", cols, ")", collapse = ", "))
}


# Dimensions ----

# dimensions come from the operational SQLite database and are upserted, so
# new employees or projects show up and nothing is duplicated on reruns
load_dimensions <- function(my, lite, dates) {
  d <- seq(min(as.Date(dates)), max(as.Date(dates)), by = "day")
  ds <- as.character(d)
  m <- as.integer(substr(ds, 6, 7))
  batch_insert(my, "dim_date",
               c("date_key", "full_date", "yr", "qtr", "mon", "day_of_month", "day_of_week", "is_weekend"),
               sprintf("(%d,'%s',%d,%d,%d,%d,%d,%d)", date_key(ds), ds,
                       as.integer(substr(ds, 1, 4)), (m - 1) %/% 3 + 1, m,
                       as.integer(substr(ds, 9, 10)), as.integer(format(d, "%u")),
                       as.integer(format(d, "%u") %in% c("6", "7"))),
               "ON DUPLICATE KEY UPDATE date_key = date_key")
  
  mk <- unique(month_key(ds))
  mm <- mk %% 100
  batch_insert(my, "dim_month", c("month_key", "yr", "qtr", "mon", "month_name"),
               sprintf("(%d,%d,%d,%d,'%s')", mk, mk %/% 100, (mm - 1) %/% 3 + 1, mm,
                       toupper(month.abb[mm])),
               "ON DUPLICATE KEY UPDATE month_key = month_key")
  
  e <- dbGetQuery(lite, "SELECT employee_id, first_name || ' ' || last_name AS name,
                                title, manager_id FROM employee")
  cols <- c("employee_id", "employee_name", "title", "approver_id")
  batch_insert(my, "dim_employee", cols,
               paste0("(", q(e$employee_id), ",", q(e$name), ",", q(e$title), ",",
                      q(e$manager_id), ")"),
               upsert_clause(cols[-1]))
  
  cl <- dbGetQuery(lite, "SELECT client_id, client_name, country, currency_code FROM client")
  cols <- c("client_id", "client_name", "country", "home_currency")
  batch_insert(my, "dim_client", cols,
               paste0("(", q(cl$client_id), ",", q(cl$client_name), ",", q(cl$country), ",",
                      q(cl$currency_code), ")"),
               upsert_clause(cols[-1]))
  
  pr <- dbGetQuery(lite, "SELECT project_id, client_id, project_name, budget_usd,
                                 start_date, end_date FROM project")
  cols <- c("project_id", "client_id", "project_name", "budget_usd", "start_date", "end_date")
  batch_insert(my, "dim_project", cols,
               paste0("(", q(pr$project_id), ",", q(pr$client_id), ",", q(pr$project_name), ",",
                      sprintf("%.2f", as.numeric(pr$budget_usd)), ",", q(pr$start_date), ",",
                      q(pr$end_date), ")"),
               upsert_clause(cols[-1]))
  
  ct <- dbGetQuery(lite, "SELECT s.subcategory_id, c.name AS category, s.name AS subcategory
                          FROM subcategory s JOIN category c ON c.category_id = s.category_id")
  cols <- c("subcategory_id", "category", "subcategory")
  batch_insert(my, "dim_category", cols,
               paste0("(", ct$subcategory_id, ",", q(ct$category), ",", q(ct$subcategory), ")"),
               upsert_clause(cols[-1]))
  ct
}


# Facts ----

extract_allocations <- function(mg) {
  mg$aggregate('[
    {"$match": {"status": {"$in": ["approved", "submitted"]}}},
    {"$unwind": "$lines"},
    {"$unwind": "$lines.allocations"},
    {"$project": {"_id": 0, "status": 1,
                  "employee_id": "$employee.employee_id",
                  "txn_id": "$lines.txn_id",
                  "txn_date": "$lines.txn_date",
                  "category": "$lines.category",
                  "subcategory": "$lines.subcategory",
                  "currency": "$lines.currency",
                  "refund": "$lines.refund",
                  "project_id": "$lines.allocations.project_id",
                  "client_id": "$lines.allocations.client_id",
                  "pct": "$lines.allocations.pct",
                  "amount": "$lines.allocations.amount",
                  "amount_usd": "$lines.allocations.amount_usd"}}]',
               options = '{"allowDiskUse": true}')
}


# the detail fact is reloaded from the current reports on every run (inside the
# load transaction), so a reallocated or rebuilt report never leaves old rows
# behind and running the load twice gives the same datamart
load_fact_lines <- function(my, al, cats) {
  sub_id <- cats$subcategory_id[match(paste(al$category, al$subcategory),
                                      paste(cats$category, cats$subcategory))]
  tuples <- sprintf("(%d,%s,%d,%d,%s,%s,%d,%s,%s,%d,%.2f,%.2f,%.2f)",
                    as.integer(al$txn_id), q(al$project_id), date_key(al$txn_date),
                    month_key(al$txn_date), q(al$employee_id), q(al$client_id),
                    as.integer(sub_id), q(al$currency), q(al$status),
                    as.integer(al$refund), as.numeric(al$pct), as.numeric(al$amount),
                    as.numeric(al$amount_usd))
  
  cols <- c("txn_id", "project_id", "date_key", "month_key", "employee_id", "client_id",
            "subcategory_id", "currency_code", "report_status", "is_refund", "alloc_pct",
            "amount_local", "amount_usd")
  dbExecute(my, "DELETE FROM fact_expense_line")
  batch_insert(my, "fact_expense_line", cols, tuples)
}


# rebuilds the one big table at three grains from the detail fact
# avg_usd is the average expense line, refunds are kept apart so they do not
# drag the average down
build_category_period <- function(my) {
  dbExecute(my, "DELETE FROM fact_category_period")
  
  # the column list, the measures and the joins are the same for all three
  # grains; only the period columns and the GROUP BY change
  insert_cols <- "INSERT INTO fact_category_period (period_type, yr, qtr, mon,
                    client_id, client_name, project_id, project_name, category,
                    n_lines, total_usd, avg_usd, refunds_usd)"
  measures <- "k.category, COUNT(*), SUM(f.amount_usd),
               AVG(CASE WHEN f.is_refund = 0 THEN f.amount_usd END),
               SUM(CASE WHEN f.is_refund = 1 THEN f.amount_usd ELSE 0 END)"
  joins <- "FROM fact_expense_line f
            JOIN dim_month m ON m.month_key = f.month_key
            JOIN dim_client c ON c.client_id = f.client_id
            JOIN dim_project p ON p.project_id = f.project_id
            JOIN dim_category k ON k.subcategory_id = f.subcategory_id"
  dims <- "f.client_id, c.client_name, f.project_id, p.project_name, k.category"
  
  # month rows
  dbExecute(my, paste(insert_cols,
                      "SELECT 'month', m.yr, m.qtr, m.mon, f.client_id, c.client_name, f.project_id,
            p.project_name,", measures, joins,
                      "GROUP BY m.yr, m.qtr, m.mon,", dims))
  
  # quarter rows, mon is 0 because key columns cannot be NULL
  dbExecute(my, paste(insert_cols,
                      "SELECT 'quarter', m.yr, m.qtr, 0, f.client_id, c.client_name, f.project_id,
            p.project_name,", measures, joins,
                      "GROUP BY m.yr, m.qtr,", dims))
  
  # year rows, qtr and mon are 0
  dbExecute(my, paste(insert_cols,
                      "SELECT 'year', m.yr, 0, 0, f.client_id, c.client_name, f.project_id,
            p.project_name,", measures, joins,
                      "GROUP BY m.yr,", dims))
}


build_project_month <- function(my) {
  dbExecute(my, "DELETE FROM fact_project_month")
  dbExecute(my, "
    INSERT INTO fact_project_month (project_id, month_key, yr, client_id, spent_usd,
                                    cum_spent_usd, budget_usd, pct_budget_used)
    SELECT project_id, month_key, yr, client_id, spent,
           SUM(spent) OVER w,
           budget_usd,
           ROUND(100 * SUM(spent) OVER w / budget_usd, 2)
    FROM (SELECT f.project_id, f.month_key, m.yr, f.client_id, p.budget_usd,
                 SUM(f.amount_usd) AS spent
          FROM fact_expense_line f
          JOIN dim_month m ON m.month_key = f.month_key
          JOIN dim_project p ON p.project_id = f.project_id
          GROUP BY f.project_id, f.month_key, m.yr, f.client_id, p.budget_usd) s
    WINDOW w AS (PARTITION BY project_id ORDER BY month_key)")
}


# Main ----

run_datamart <- function() {
  t0 <- Sys.time()
  # MySQL is connected first since it is the one most likely to fail (service
  # powered off); if it fails nothing else is open yet
  my <- dbConnect(RMySQL::MySQL(), host = mysql_cfg$host, port = mysql_cfg$port,
                  user = mysql_cfg$user, password = mysql_cfg$password,
                  dbname = mysql_cfg$dbname)
  lite <- dbConnect(RSQLite::SQLite(), sqlite_path)
  mg <- mongo(collection = mongo_coll, db = mongo_db, url = atlas_url)
  on.exit({
    dbDisconnect(my)
    dbDisconnect(lite)
    mg$disconnect()
  })
  
  # only one loader works on the datamart at a time; a second session waits
  # here for up to 5 minutes. Readers are not blocked by this lock
  got <- dbGetQuery(my, "SELECT GET_LOCK('erasmus_datamart_load', 300) AS ok")$ok
  if (is.na(got) || got != 1) stop("another load is running, try again later")
  
  create_schema(my)
  
  al <- extract_allocations(mg)
  if (nrow(al) == 0) {
    invisible(dbGetQuery(my, "SELECT RELEASE_LOCK('erasmus_datamart_load')"))
    stop("no approved or submitted report lines in mongo, run program 3 first")
  }
  cat("allocation rows from mongo:", nrow(al), "\n")
  
  # everything below is one transaction, so a dashboard reading during the load
  # keeps seeing the last committed datamart and never a half built one
  dbBegin(my)
  ok <- tryCatch({
    cats <- load_dimensions(my, lite, al$txn_date)
    load_fact_lines(my, al, cats)
    build_category_period(my)
    build_project_month(my)
    dbCommit(my)
    TRUE
  }, error = function(e) {
    dbRollback(my)
    message("load failed, rolled back: ", conditionMessage(e))
    FALSE
  })
  invisible(dbGetQuery(my, "SELECT RELEASE_LOCK('erasmus_datamart_load')"))
  if (!ok) return(invisible(NULL))
  
  # quick checks
  for (t in c("dim_date", "dim_employee", "dim_project", "fact_expense_line",
              "fact_category_period", "fact_project_month")) {
    cat(t, ":", dbGetQuery(my, paste("SELECT COUNT(*) AS n FROM", t))$n, "rows\n")
  }
  
  # the datamart total should match what mongo allocated
  mysql_total <- dbGetQuery(my, "SELECT SUM(amount_usd) AS s FROM fact_expense_line")$s
  cat("usd in mongo allocations:", sprintf("%.2f", sum(al$amount_usd)),
      " usd in datamart:", sprintf("%.2f", mysql_total), "\n")
  
  invisible(dbGetQuery(my, "ANALYZE TABLE fact_expense_line, fact_category_period"))
  print(dbGetQuery(my, "SELECT TABLE_NAME, PARTITION_NAME, TABLE_ROWS
                        FROM information_schema.PARTITIONS
                        WHERE TABLE_SCHEMA = DATABASE() AND PARTITION_NAME IS NOT NULL
                        ORDER BY TABLE_NAME, PARTITION_ORDINAL_POSITION"))
  print(dbGetQuery(my, "SELECT yr, qtr, client_name, project_id, category, total_usd, avg_usd
                        FROM fact_category_period
                        WHERE period_type = 'quarter'
                        ORDER BY total_usd DESC LIMIT 5"))
  cat("time:", round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1), "sec\n")
}

run_datamart()