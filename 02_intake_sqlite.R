# CS5200 Practicum II
# Program 2: intake agent
# Author: Mohana Harshita Rangubhotla
# Picks up new transaction CSVs from data/intake, loads them into a normalized
# SQLite database and moves each loaded file to data/processed
# Safe to run from several sessions at once (see notes in load_file)

# Setup ----

rm(list = ls())

pkgs <- c("DBI", "RSQLite")
for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p, repos = "https://cloud.r-project.org")
}
library(DBI)
library(RSQLite)

data_dir <- "data"
intake_dir <- file.path(data_dir, "intake")
processed_dir <- file.path(data_dir, "processed")
master_dir <- file.path(data_dir, "master")
db_path <- file.path(data_dir, "expenses.db")
dir.create(processed_dir, recursive = TRUE, showWarnings = FALSE)

# each bank exports dates its own way, the bank comes from the file name
date_formats <- c("American Express" = "%m/%d/%Y", "Citi Platinum" = "%Y-%m-%d",
                  "Chase Sapphire" = "%m/%d/%Y", "Barclays" = "%d/%m/%Y")
currency_alias <- c("US$" = "USD", "$" = "USD", "EURO" = "EUR")


# Database setup ----

connect_db <- function(path) {
  con <- dbConnect(RSQLite::SQLite(), path)
  # WAL lets readers keep reading while a loader writes
  # busy_timeout makes a second loader wait instead of failing right away
  invisible(dbGetQuery(con, "PRAGMA journal_mode = WAL"))
  invisible(dbGetQuery(con, "PRAGMA busy_timeout = 15000"))
  dbExecute(con, "PRAGMA foreign_keys = ON")
  con
}


create_schema <- function(con) {
  ddl <- c(
    "CREATE TABLE IF NOT EXISTS client (
       client_id TEXT PRIMARY KEY,
       client_name TEXT NOT NULL,
       country TEXT,
       currency_code TEXT REFERENCES currency(currency_code))",
    "CREATE TABLE IF NOT EXISTS project (
       project_id TEXT PRIMARY KEY,
       client_id TEXT NOT NULL REFERENCES client(client_id),
       project_name TEXT,
       start_date TEXT,
       end_date TEXT,
       budget_usd REAL)",
    "CREATE TABLE IF NOT EXISTS employee (
       employee_id TEXT PRIMARY KEY,
       first_name TEXT NOT NULL,
       last_name TEXT NOT NULL,
       title TEXT,
       manager_id TEXT REFERENCES employee(employee_id),
       email TEXT)",
    "CREATE TABLE IF NOT EXISTS assignment (
       employee_id TEXT REFERENCES employee(employee_id),
       project_id TEXT REFERENCES project(project_id),
       PRIMARY KEY (employee_id, project_id))",
    "CREATE TABLE IF NOT EXISTS bank (
       bank_id INTEGER PRIMARY KEY,
       bank_name TEXT UNIQUE NOT NULL)",
    "CREATE TABLE IF NOT EXISTS card (
       card_id INTEGER PRIMARY KEY,
       employee_id TEXT NOT NULL REFERENCES employee(employee_id),
       bank_id INTEGER NOT NULL REFERENCES bank(bank_id),
       last4 TEXT,
       UNIQUE (employee_id, bank_id))",
    "CREATE TABLE IF NOT EXISTS currency (
       currency_code TEXT PRIMARY KEY)",
    "CREATE TABLE IF NOT EXISTS fx_rate (
       rate_date TEXT,
       currency_code TEXT REFERENCES currency(currency_code),
       units_per_usd REAL NOT NULL,
       PRIMARY KEY (rate_date, currency_code))",
    "CREATE TABLE IF NOT EXISTS category (
       category_id INTEGER PRIMARY KEY,
       name TEXT UNIQUE NOT NULL)",
    "CREATE TABLE IF NOT EXISTS subcategory (
       subcategory_id INTEGER PRIMARY KEY,
       category_id INTEGER NOT NULL REFERENCES category(category_id),
       name TEXT NOT NULL,
       UNIQUE (category_id, name))",
    "CREATE TABLE IF NOT EXISTS merchant (
       merchant_id INTEGER PRIMARY KEY,
       name TEXT UNIQUE NOT NULL)",
    # the schema is 3NF with one documented exception: txn.card_id also
    # follows from file_id. It is kept on purpose because almost every query
    # filters transactions by card and date (see idx_txn_card_date) and it
    # saves a join per query. It is written once at load time and never
    # updated, so it cannot drift apart from intake_file
    "CREATE TABLE IF NOT EXISTS intake_file (
       file_id INTEGER PRIMARY KEY,
       file_name TEXT UNIQUE NOT NULL,
       card_id INTEGER REFERENCES card(card_id),
       stmt_month TEXT,
       n_rows INTEGER,
       n_dup INTEGER,
       loaded_at TEXT)",
    "CREATE TABLE IF NOT EXISTS txn (
       txn_id INTEGER PRIMARY KEY,
       file_id INTEGER NOT NULL REFERENCES intake_file(file_id),
       card_id INTEGER NOT NULL REFERENCES card(card_id),
       txn_date TEXT NOT NULL,
       merchant_id INTEGER REFERENCES merchant(merchant_id),
       subcategory_id INTEGER REFERENCES subcategory(subcategory_id),
       currency_code TEXT REFERENCES currency(currency_code),
       amount REAL NOT NULL,
       billable INTEGER,
       is_refund INTEGER,
       is_dup INTEGER)",
    "CREATE INDEX IF NOT EXISTS idx_txn_card_date ON txn(card_id, txn_date)",
    "CREATE INDEX IF NOT EXISTS idx_txn_date ON txn(txn_date)",
    "CREATE INDEX IF NOT EXISTS idx_txn_file ON txn(file_id)"
  )
  for (s in ddl) dbExecute(con, s)
}


# Master data ----

# master data would already live in the company database, here we seed it once
# from the generator output; the count check runs inside the write lock so two
# sessions starting together cannot both seed it
load_master <- function(con, dir) {
  rd <- function(f) read.csv(file.path(dir, f), colClasses = "character")
  dbExecute(con, "BEGIN IMMEDIATE")
  tryCatch({
    if (dbGetQuery(con, "SELECT COUNT(*) AS n FROM employee")$n > 0) {
      dbExecute(con, "COMMIT")
      return(invisible(FALSE))
    }
    cl <- rd("clients.csv")
    pr <- rd("projects.csv")
    em <- rd("employees.csv")
    asg <- rd("assignments.csv")
    cd <- rd("cards.csv")
    fx <- rd("fx_rates.csv")
    ct <- rd("categories.csv")
    
    dbExecute(con, "INSERT INTO currency VALUES (?)", params = list(unique(fx$currency)))
    dbExecute(con, "INSERT INTO client VALUES (?,?,?,?)",
              params = unname(as.list(cl[, c("client_id", "client_name", "country", "currency")])))
    dbExecute(con, "INSERT INTO project VALUES (?,?,?,?,?,?)",
              params = unname(as.list(pr)))
    # principals first so the manager foreign key is satisfied
    em <- em[order(!is.na(em$manager_id)), ]
    dbExecute(con, "INSERT INTO employee VALUES (?,?,?,?,?,?)",
              params = unname(as.list(em[, c("employee_id", "first_name", "last_name",
                                             "title", "manager_id", "email")])))
    dbExecute(con, "INSERT INTO assignment VALUES (?,?)", params = unname(as.list(asg)))
    dbExecute(con, "INSERT INTO bank(bank_name) VALUES (?)", params = list(unique(cd$bank)))
    dbExecute(con, "INSERT INTO card(employee_id, bank_id, last4)
                    SELECT ?, bank_id, ? FROM bank WHERE bank_name = ?",
              params = list(cd$employee_id, cd$last4, cd$bank))
    dbExecute(con, "INSERT INTO fx_rate VALUES (?,?,?)", params = unname(as.list(fx)))
    dbExecute(con, "INSERT INTO category(name) VALUES (?)", params = list(unique(ct$category)))
    dbExecute(con, "INSERT INTO subcategory(category_id, name)
                    SELECT category_id, ? FROM category WHERE name = ?",
              params = list(ct$subcategory, ct$category))
    dbExecute(con, "COMMIT")
    invisible(TRUE)
  }, error = function(e) {
    dbExecute(con, "ROLLBACK")
    stop("master load failed: ", conditionMessage(e))
  })
}


# Lookup helpers ----

# named vectors used as hash maps so lookups happen in R, not one query per row
load_cache <- function(con) {
  cache <- new.env()
  m <- dbGetQuery(con, "SELECT merchant_id, name FROM merchant")
  cache$merchant <- setNames(m$merchant_id, m$name)
  s <- dbGetQuery(con, "SELECT s.subcategory_id, c.name || '|' || s.name AS k
                        FROM subcategory s JOIN category c ON c.category_id = s.category_id")
  cache$subcat <- setNames(s$subcategory_id, s$k)
  e <- dbGetQuery(con, "SELECT employee_id, last_name || ', ' || first_name AS k FROM employee")
  cache$emp <- setNames(e$employee_id, e$k)
  k <- dbGetQuery(con, "SELECT c.card_id, c.employee_id || '|' || b.bank_name AS k
                        FROM card c JOIN bank b ON b.bank_id = c.bank_id")
  cache$card <- setNames(k$card_id, k$k)
  cache
}


# file names look like "Okafor, Amara NOV 2026 -- Barclays.csv"
parse_filename <- function(fname) {
  parts <- strsplit(substr(fname, 1, nchar(fname) - 4), " -- ", fixed = TRUE)[[1]]
  tok <- strsplit(parts[1], " ", fixed = TRUE)[[1]]
  n <- length(tok)
  mon <- match(toupper(tok[n - 1]), toupper(month.abb))
  yr <- suppressWarnings(as.integer(tok[n]))
  # needs a bank part, at least "Last, First MON YEAR", a real month and a year
  if (length(parts) != 2 || n < 4 || is.na(mon) || is.na(yr)) return(NULL)
  list(name = paste(tok[1:(n - 2)], collapse = " "),
       bank = parts[2],
       month = sprintf("%04d-%02d", yr, mon))
}


parse_dates <- function(x, bank) {
  fmt <- if (bank %in% names(date_formats)) date_formats[[bank]] else "%Y-%m-%d"
  format(as.Date(x, format = fmt), "%Y-%m-%d")
}


# banks add CREDIT to the description of a refund; the refund flag already
# records that, so the suffix is dropped and the refund keeps its merchant
clean_merchant <- function(x) {
  x <- trimws(x)
  cr <- endsWith(x, " CREDIT")
  x[cr] <- substr(x[cr], 1, nchar(x[cr]) - 7)
  x
}


norm_currency <- function(x) {
  u <- toupper(trimws(x))
  out <- currency_alias[u]
  unname(ifelse(is.na(out), u, out))
}


# looks up merchant ids and adds any merchant we have not seen before
merchant_ids <- function(con, cache, nm) {
  miss <- setdiff(unique(nm), names(cache$merchant))
  if (length(miss) > 0) {
    dbExecute(con, "INSERT OR IGNORE INTO merchant(name) VALUES (?)", params = list(miss))
    q <- dbGetQuery(con, paste0("SELECT merchant_id, name FROM merchant WHERE name IN (",
                                paste(rep("?", length(miss)), collapse = ","), ")"),
                    params = as.list(miss))
    cache$merchant <- c(cache$merchant, setNames(q$merchant_id, q$name))
  }
  unname(cache$merchant[nm])
}


# same idea for subcategories, new ones are rare so a loop is fine
subcat_ids <- function(con, cache, cat, sub) {
  key <- paste(cat, sub, sep = "|")
  for (k in setdiff(unique(key), names(cache$subcat))) {
    p <- strsplit(k, "|", fixed = TRUE)[[1]]
    dbExecute(con, "INSERT OR IGNORE INTO category(name) VALUES (?)", params = list(p[1]))
    dbExecute(con, "INSERT OR IGNORE INTO subcategory(category_id, name)
                    SELECT category_id, ? FROM category WHERE name = ?",
              params = list(p[2], p[1]))
    cache$subcat[k] <- dbGetQuery(con, "SELECT s.subcategory_id FROM subcategory s
                                        JOIN category c ON c.category_id = s.category_id
                                        WHERE c.name = ? AND s.name = ?",
                                  params = list(p[1], p[2]))$subcategory_id
  }
  unname(cache$subcat[key])
}


card_id_for <- function(con, cache, emp_id, bank) {
  key <- paste(emp_id, bank, sep = "|")
  if (is.na(cache$card[key])) {
    # a card we did not know about, register it
    dbExecute(con, "INSERT OR IGNORE INTO bank(bank_name) VALUES (?)", params = list(bank))
    dbExecute(con, "INSERT OR IGNORE INTO card(employee_id, bank_id)
                    SELECT ?, bank_id FROM bank WHERE bank_name = ?",
              params = list(emp_id, bank))
    cache$card[key] <- dbGetQuery(con, "SELECT c.card_id FROM card c JOIN bank b
                                        ON b.bank_id = c.bank_id
                                        WHERE c.employee_id = ? AND b.bank_name = ?",
                                  params = list(emp_id, bank))$card_id
  }
  unname(cache$card[key])
}


# File loading ----

# loads one file as a single transaction, either every row goes in or none do
# the UNIQUE file_name in intake_file is the claim: if another session already
# loaded this file the insert fails and we roll back
load_file <- function(con, cache, path, valid_ccy) {
  fname <- basename(path)
  info <- parse_filename(fname)
  if (is.null(info)) {
    message("skipped, file name not in expected format: ", fname)
    return("bad_name")
  }
  emp_id <- unname(cache$emp[info$name])
  if (is.na(emp_id)) {
    message("skipped, unknown employee: ", fname)
    return("unknown_employee")
  }
  
  raw <- read.csv(path, colClasses = "character")
  dates <- parse_dates(raw$Date, info$bank)
  amt <- suppressWarnings(as.numeric(raw$Amount))
  ccy <- norm_currency(raw$Currency)
  
  bad <- is.na(dates) | is.na(amt) | !(ccy %in% valid_ccy)
  if (any(bad)) message(sum(bad), " bad rows dropped from ", fname)
  raw <- raw[!bad, ]
  dates <- dates[!bad]
  amt <- amt[!bad]
  ccy <- ccy[!bad]
  n <- nrow(raw)
  
  # an exact repeat of date, merchant, amount and currency in one statement is
  # most likely a double posting; we keep it but flag it for the report
  dup <- duplicated(paste(dates, raw$Description, amt, ccy))
  
  tryCatch({
    dbExecute(con, "BEGIN IMMEDIATE")
    card <- card_id_for(con, cache, emp_id, info$bank)
    dbExecute(con, "INSERT INTO intake_file(file_name, card_id, stmt_month,
                                            n_rows, n_dup, loaded_at)
                    VALUES (?,?,?,?,?,datetime('now'))",
              params = list(fname, card, info$month, n, sum(dup)))
    fid <- dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id
    
    if (n > 0) {
      dbExecute(con, "INSERT INTO txn(file_id, card_id, txn_date, merchant_id, subcategory_id,
                                      currency_code, amount, billable, is_refund, is_dup)
                      VALUES (?,?,?,?,?,?,?,?,?,?)",
                params = list(rep(fid, n), rep(card, n), dates,
                              merchant_ids(con, cache, clean_merchant(raw$Description)),
                              subcat_ids(con, cache, raw$Category, raw$Subcategory),
                              ccy, amt,
                              as.integer(toupper(raw$Billable) == "Y"),
                              as.integer(amt > 0),
                              as.integer(dup)))
    }
    dbExecute(con, "COMMIT")
    "loaded"
  }, error = function(e) {
    try(dbExecute(con, "ROLLBACK"), silent = TRUE)
    if (grepl("UNIQUE constraint failed: intake_file", conditionMessage(e), fixed = TRUE)) {
      "already_loaded"
    } else {
      message("error on ", fname, ": ", conditionMessage(e))
      "error"
    }
  })
}


move_file <- function(path) {
  # another session may have moved it already, that is fine
  invisible(suppressWarnings(file.rename(path, file.path(processed_dir, basename(path)))))
}


# Main ----

run_intake <- function() {
  t0 <- Sys.time()
  con <- connect_db(db_path)
  on.exit(dbDisconnect(con))
  
  create_schema(con)
  load_master(con, master_dir)
  cache <- load_cache(con)
  valid_ccy <- dbGetQuery(con, "SELECT currency_code FROM currency")$currency_code
  
  files <- list.files(intake_dir, pattern = "\\.csv$", full.names = TRUE)
  done <- dbGetQuery(con, "SELECT file_name FROM intake_file")$file_name
  status <- rep("already_loaded", length(files))
  
  for (i in which(!(basename(files) %in% done))) {
    status[i] <- load_file(con, cache, files[i], valid_ccy)
    # a rolled back file may have added ids to the cache that were never
    # committed, so the cache is reloaded from the database
    if (status[i] %in% c("already_loaded", "error")) cache <- load_cache(con)
  }
  # files are moved only after their transaction committed, so a crash in
  # between just means the next run sees them in intake_file and moves them
  for (i in which(status %in% c("loaded", "already_loaded"))) move_file(files[i])
  
  print(table(status))
  print(dbGetQuery(con, "SELECT COUNT(*) AS files FROM intake_file"))
  print(dbGetQuery(con, "SELECT COUNT(*) AS txns, SUM(is_dup) AS flagged_dups,
                                SUM(is_refund) AS refunds FROM txn"))
  print(dbGetQuery(con, "SELECT t.txn_id, t.txn_date, m.name AS merchant, t.amount,
                                t.currency_code
                         FROM txn t JOIN merchant m ON m.merchant_id = t.merchant_id
                         LIMIT 5"))
  cat("time:", round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1), "sec\n")
}

run_intake()