# CS5200 Practicum II
# Program 3: expense reports
# Author: Mohana Harshita Rangubhotla
# Stands in for the expense reporting web app. Reads the loaded transactions
# from SQLite, groups them into one report per employee per month, allocates
# billable lines to projects (sometimes split across two) and stores the
# reports as documents in MongoDB Atlas

# Setup ----

rm(list = ls())
set.seed(5203)

pkgs <- c("DBI", "RSQLite", "mongolite", "jsonlite")
for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p, repos = "https://cloud.r-project.org")
}
library(DBI)
library(RSQLite)
library(mongolite)

db_path <- file.path("data", "expenses.db")

atlas_url <- Sys.getenv("ATLAS_URL")
mongo_db <- "erasmus"
mongo_coll <- "expense_reports"

# chance that a billable line is split between two of the employee's projects
split_rate <- 0.3


# Extract from SQLite ----

# pulls every non duplicate transaction with what the report needs
# amount_usd uses the rate on the day of the charge
# claim amounts are flipped to positive: an expense is money owed to the
# employee, a refund reduces the claim
extract_lines <- function(con) {
  dbGetQuery(con, "
    SELECT t.txn_id, t.txn_date, substr(t.txn_date, 1, 7) AS period,
           c.employee_id, m.name AS merchant, cat.name AS category,
           s.name AS subcategory, t.currency_code,
           -t.amount AS claim, ROUND(-t.amount / f.units_per_usd, 2) AS claim_usd,
           t.billable, t.is_refund
    FROM txn t
    LEFT JOIN fx_rate f ON f.rate_date = t.txn_date AND f.currency_code = t.currency_code
    JOIN card c ON c.card_id = t.card_id
    JOIN merchant m ON m.merchant_id = t.merchant_id
    JOIN subcategory s ON s.subcategory_id = t.subcategory_id
    JOIN category cat ON cat.category_id = s.category_id
    WHERE t.is_dup = 0
    ORDER BY c.employee_id, t.txn_date, t.txn_id")
}


# each employee's projects with client details, as a list keyed by employee
load_projects <- function(con) {
  p <- dbGetQuery(con, "
    SELECT a.employee_id, p.project_id, p.project_name, c.client_id,
           c.client_name, c.currency_code
    FROM assignment a
    JOIN project p ON p.project_id = a.project_id
    JOIN client c ON c.client_id = p.client_id")
  split(p, p$employee_id)
}


load_people <- function(con) {
  e <- dbGetQuery(con, "SELECT employee_id, first_name, last_name, title, email,
                               manager_id FROM employee")
  e$name <- paste(e$first_name, e$last_name)
  # principals have no manager, another principal approves for them
  principals <- e$employee_id[e$title == "Principal"]
  no_mgr <- which(is.na(e$manager_id))
  for (i in no_mgr) {
    others <- setdiff(principals, e$employee_id[i])
    e$manager_id[i] <- others[sample.int(length(others), 1)]
  }
  e
}


# Build reports ----

# allocate one billable charge to the employee's projects
# about 30% of the time (split_rate) the charge is shared between two
# projects
allocate <- function(ccy, claim, claim_usd, projs) {
  n <- nrow(projs)

  # split only if the employee is on more than one project
  if (n > 1 && runif(1) < split_rate) {
    pick <- sample(n, 2)                       # two different projects
    first <- sample(c(50, 60, 70), 1)          # 50/50, 60/40 or 70/30
    pct <- c(first, 100 - first)
  } else {
    # one project: prefer a client that bills in the same currency as the
    # charge, since that is probably the trip it came from
    hit <- which(projs$currency_code == ccy)
    pick <- if (length(hit) > 0) hit[sample.int(length(hit), 1)] else sample.int(n, 1)
    pct <- 100
  }

  # each share in the charge currency and in USD
  amt <- round(claim * pct / 100, 2)
  usd <- round(claim_usd * pct / 100, 2)

  # rounding each share can lose or add a cent (203.83 at 70/30 for example),
  # so the last share is set to whatever is left; the shares then always add
  # back to the original amount
  k <- length(pct)
  amt[k] <- round(claim - sum(amt[-k]), 2)
  usd[k] <- round(claim_usd - sum(usd[-k]), 2)

  # one row per project share, this becomes the allocations list of the line
  data.frame(project_id = projs$project_id[pick], project_name = projs$project_name[pick],
             client_id = projs$client_id[pick], client_name = projs$client_name[pick],
             pct = pct, amount = amt, amount_usd = usd, stringsAsFactors = FALSE)
}


# builds one report document as a JSON string
build_report <- function(rows, person, approver, projs, status) {
  n <- nrow(rows)
  lines <- vector("list", n)
  alloc_all <- vector("list", n)

  for (i in seq_len(n)) {
    r <- rows[i, ]
    # an employee with no project cannot bill anything, the line stays unallocated
    allocs <- if (r$billable == 1 && !is.null(projs) && nrow(projs) > 0)
      allocate(r$currency_code, r$claim, r$claim_usd, projs) else NULL
    alloc_all[[i]] <- allocs
    lines[[i]] <- list(
      txn_id = r$txn_id, txn_date = r$txn_date, merchant = r$merchant,
      category = r$category, subcategory = r$subcategory,
      currency = r$currency_code, amount = r$claim, amount_usd = r$claim_usd,
      billable = r$billable == 1, refund = r$is_refund == 1,
      allocations = if (is.null(allocs)) list() else allocs
    )
  }

  # subtotal per project, this is what billing uses later
  a <- do.call(rbind, alloc_all)
  subtotals <- list()
  if (!is.null(a)) {
    key <- unique(a[, c("project_id", "project_name", "client_id", "client_name")])
    key$amount_usd <- as.numeric(round(tapply(a$amount_usd, a$project_id, sum)[key$project_id], 2))
    subtotals <- key
  }

  period <- rows$period[1]
  doc <- list(
    `_id` = paste("ER", person$employee_id, period, sep = "-"),
    period = period,
    status = status,
    employee = list(employee_id = person$employee_id, name = person$name,
                    title = person$title, email = person$email),
    approver = list(employee_id = approver$employee_id, name = approver$name),
    submitted_on = if (status == "draft") NULL else format(as.Date(paste0(period, "-01")) + 33, "%Y-%m-%d"),
    total_usd = round(sum(rows$claim_usd), 2),
    billable_usd = round(sum(rows$claim_usd[rows$billable == 1]), 2),
    lines = lines,
    project_subtotals = subtotals
  )
  jsonlite::toJSON(doc, auto_unbox = TRUE, digits = NA, null = "null")
}


# Main ----

run_reports <- function() {
  t0 <- Sys.time()
  con <- dbConnect(RSQLite::SQLite(), db_path)
  mg <- mongo(collection = mongo_coll, db = mongo_db, url = atlas_url)
  on.exit({
    dbDisconnect(con)
    mg$disconnect()
  })
  invisible(dbGetQuery(con, "PRAGMA busy_timeout = 15000"))

  # the reports are rebuilt from SQLite on every run: report lines point at
  # SQLite txn ids, so rebuilding keeps them in step with the current
  # database. Program 4 reloads the datamart from these reports each time too
  mg$drop()

  tx <- extract_lines(con)
  # a charge with no rate for its day cannot be converted, so it is left out
  # and counted instead of silently disappearing in a join
  no_rate <- is.na(tx$claim_usd)
  if (any(no_rate)) cat("left out, no fx rate for that day:", sum(no_rate), "\n")
  tx <- tx[!no_rate, ]
  proj_by_emp <- load_projects(con)
  people <- load_people(con)

  # one report per employee per month
  groups <- split(seq_len(nrow(tx)), paste(tx$employee_id, tx$period, sep = "-"))

  # older months are approved, the newest month is still being filed
  last_period <- max(tx$period)
  docs <- character(length(groups))
  for (j in seq_along(groups)) {
    rows <- tx[groups[[j]], ]
    emp_id <- rows$employee_id[1]
    person <- people[people$employee_id == emp_id, ]
    approver <- people[people$employee_id == person$manager_id, ]
    status <- if (rows$period[1] < last_period) "approved" else
      sample(c("submitted", "draft"), 1, prob = c(.6, .4))
    docs[j] <- build_report(rows, person, approver, proj_by_emp[[emp_id]], status)
  }

  # inserted in batches of 25; larger batches stalled on our connection to Atlas
  n_ok <- 0
  for (b in split(seq_along(docs), ceiling(seq_along(docs) / 25))) {
    res <- mg$insert(docs[b])
    n_ok <- n_ok + res$nInserted
  }
  cat("reports inserted:", n_ok, "\n")

  mg$index(add = '{"period": 1, "status": 1}')
  mg$index(add = '{"employee.employee_id": 1}')
  mg$index(add = '{"project_subtotals.client_id": 1}')

  print(mg$aggregate('[{"$group": {"_id": "$status", "reports": {"$sum": 1}}}]'))
  # a split line, like the 50/50 example in the spec
  ex <- mg$aggregate('[
    {"$unwind": "$lines"},
    {"$match": {"lines.allocations.1": {"$exists": true}}},
    {"$limit": 1},
    {"$project": {"_id": 1, "lines.txn_date": 1, "lines.currency": 1,
                  "lines.amount": 1, "lines.subcategory": 1,
                  "lines.allocations.project_id": 1, "lines.allocations.pct": 1,
                  "lines.allocations.client_name": 1}}]')
  print(jsonlite::toJSON(ex, auto_unbox = TRUE, pretty = TRUE))
  cat("time:", round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1), "sec\n")
}

run_reports()
