# CS5200 Practicum II
# Program 1: synthetic data generator
# Author: Mohana Harshita Rangubhotla
# Creates master data (clients, projects, employees, assignments, cards, fx rates)
# and one transaction CSV per card per month in data/intake

# Synthetic data design (fixed seed 5200, so every run gives the same data)
#   clients: 8 offshore operators, each billing in its home currency
#            (USD, EUR, BRL, NOK, GBP, NGN); 2 to 4 projects each with a
#            budget drawn uniformly between 150k and 900k USD
#   employees: 60, about one in eight is a principal who approves reports;
#            each works on 1 to 3 projects and holds 1 to 3 cards
#   volume: 18 months from June 2025; charges per employee per month are
#            uniform 15 to 45, split over their cards as a Poisson count,
#            and about 10 percent of card months are empty
#   amounts: lognormal per subcategory (median 14 USD for airport food,
#            650 USD for airfare), so many small charges and a long tail;
#            converted to the trip currency with a daily random walk rate
#   formats: Amex and Chase write dates month first, Barclays day first,
#            Citi ISO; Amex labels currencies US$ and Euro
#   problems on purpose: 1.5 percent of charges refunded later in the month
#            (description ends in CREDIT), 0.4 percent posted twice

# Setup ----

rm(list = ls())
set.seed(5200)

# settings
# dev_mode makes a tiny dataset so the later programs are quick to test
dev_mode <- FALSE
n_employees <- if (dev_mode) 8 else 60
n_months <- if (dev_mode) 3 else 18
first_month <- as.Date("2025-06-01")

data_dir <- "data"
intake_dir <- file.path(data_dir, "intake")
master_dir <- file.path(data_dir, "master")
dir.create(intake_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(master_dir, recursive = TRUE, showWarnings = FALSE)

months <- seq(first_month, by = "month", length.out = n_months + 1)
all_days <- seq(first_month, months[n_months + 1] - 1, by = "day")
banks <- c("American Express", "Citi Platinum", "Chase Sapphire", "Barclays")


# Reference data ----

# clients are offshore oil and gas operators, each billed in its home currency
clients <- data.frame(
  client_id = sprintf("CL%02d", 1:8),
  client_name = c("Usiminas", "Alecor", "Nordhav Energi", "Gulf Meridian Oil",
                  "Kestrel Deepwater", "Sable Coast Petroleum", "Tidewell Resources",
                  "Ardent Subsea"),
  country = c("Brazil", "Brazil", "Norway", "USA", "UK", "Nigeria", "Netherlands", "Norway"),
  currency = c("BRL", "BRL", "NOK", "USD", "GBP", "NGN", "EUR", "NOK"),
  stringsAsFactors = FALSE
)


# expense categories and subcategories
# median_usd and sdlog drive a lognormal amount, home_share is the chance the
# charge is in USD even on a trip (flights booked from home, card fees)
cats <- data.frame(
  category = c("Travel", "Travel", "Travel", "Travel", "Lodging", "Lodging",
               "Meals", "Meals", "Communications", "Supplies", "Fees"),
  subcategory = c("Airfare", "Taxi and Rideshare", "Car Rental", "Food", "Hotel",
                  "Short Term Rental", "Restaurants", "Client Entertainment",
                  "Mobile and Data", "Safety Gear", "Card and Visa Fees"),
  weight = c(.06, .16, .04, .14, .12, .03, .24, .04, .05, .06, .06),
  median_usd = c(650, 28, 140, 14, 210, 160, 55, 180, 45, 70, 35),
  sdlog = c(.5, .6, .5, .5, .4, .5, .6, .6, .4, .7, .6),
  home_share = c(.6, .15, .1, .3, .05, .05, .1, .05, .4, .5, .7),
  billable_p = c(.95, .9, .9, .8, .95, .9, .8, .7, .5, .4, .3),
  stringsAsFactors = FALSE
)

# merchant names in the same order as cats
merchants <- list(
  c("LUFTHANSA", "UNITED AIRLINES", "LATAM AIRLINES", "KLM", "NORWEGIAN AIR"),
  c("UBER", "BOLT", "99 TAXIS", "AIRPORT TAXI"),
  c("HERTZ", "SIXT", "AVIS"),
  c("HUDSON NEWS", "PRET A MANGER", "STARBUCKS", "AIRPORT CAFE"),
  c("MARRIOTT", "HILTON", "RADISSON BLU", "IBIS", "SCANDIC"),
  c("AIRBNB", "BOOKING.COM"),
  c("FOGO DE CHAO", "LOCAL BISTRO", "THE IVY", "OUTBACK STEAKHOUSE", "HARBOUR GRILL"),
  c("CHOPS STEAKHOUSE", "SKY BAR", "GRAND CAFE"),
  c("VODAFONE", "TELENOR", "AIRALO", "CLARO"),
  c("STAPLES", "SAFETY DEPOT", "AMAZON"),
  c("FOREIGN TXN FEE", "VISA SERVICE", "LOUNGE ACCESS")
)


# Generator functions ----

gen_projects <- function(clients) {
  n_proj <- sample(2:4, nrow(clients), replace = TRUE)
  total <- sum(n_proj)
  codes <- sample(setdiff(101:999, 654), total)
  
  
  # like the example in the spec: Usiminas (client 1) gets CC100 and
  # Alecor (client 2) gets CC654
  codes[1] <- 100
  codes[n_proj[1] + 1] <- 654
  work <- c("FPSO Retrofit", "Subsea Pipeline Survey", "Riser Integrity Audit",
            "Well Abandonment Plan", "Mooring Analysis", "HSE Compliance Review")
  start <- as.Date("2025-01-01") + sample(0:200, total, replace = TRUE)
  data.frame(
    project_id = paste0("CC", codes),
    client_id = rep(clients$client_id, n_proj),
    project_name = sample(work, total, replace = TRUE),
    start_date = start,
    end_date = start + sample(365:900, total, replace = TRUE),
    budget_usd = round(runif(total, 150000, 900000), -3),
    stringsAsFactors = FALSE
  )
}


gen_employees <- function(n) {
  first <- c("Lucas", "Ingrid", "Tomas", "Amara", "Priya", "Mateus", "Sofia", "Daniel",
             "Chinedu", "Elena", "Rahul", "Freya", "Oliver", "Camila", "Kwame", "Hannah",
             "Arjun", "Marta", "Jonas", "Leila")
  last <- c("Almeida", "Berg", "Novak", "Okafor", "Iyer", "Costa", "Lindqvist", "Fischer",
         
               "Mensah", "Rossi", "Nair", "Hansen", "Walsh", "Duarte", "Kowalski", "Brennan",
            "Haugen", "Silva", "Reyes", "Vogel")
  pairs <- expand.grid(first = first, last = last, stringsAsFactors = FALSE)
  pairs <- pairs[sample(nrow(pairs), n), ]
  
  emp <- data.frame(
    employee_id = sprintf("E%03d", 1:n),
    first_name = pairs$first,
    last_name = pairs$last,
    title = sample(c("Consultant", "Senior Consultant", "Engineer", "Advisor"), n,
                   replace = TRUE, prob = c(.35, .25, .25, .15)),
    stringsAsFactors = FALSE
  )
  
  # roughly one in eight is a principal, principals approve the expense reports
  n_mgr <- max(2, n %/% 8)
  emp$title[1:n_mgr] <- "Principal"
  emp$manager_id <- c(rep(NA, n_mgr), sample(emp$employee_id[1:n_mgr], n - n_mgr, replace = TRUE))
  emp$email <- tolower(paste0(emp$first_name, ".", emp$last_name, "@erasmus-ag.com"))
  # expected number of charges per month over all of their cards
  emp$travel_level <- round(runif(n, 15, 45))
  emp
}


gen_assignments <- function(emp, projects) {
  k <- sample(1:3, nrow(emp), replace = TRUE, prob = c(.3, .45, .25))
  data.frame(
    employee_id = rep(emp$employee_id, k),
    project_id = unlist(lapply(k, function(x) sample(projects$project_id, x))),
    stringsAsFactors = FALSE
  )
}


gen_cards <- function(emp) {
  k <- sample(1:3, nrow(emp), replace = TRUE, prob = c(.25, .55, .2))
  data.frame(
    employee_id = rep(emp$employee_id, k),
    bank = unlist(lapply(k, function(x) sample(banks, x))),
    last4 = sprintf("%04d", sample(0:9999, sum(k), replace = TRUE)),
    stringsAsFactors = FALSE
  )
}


# daily rates as a random walk around a realistic starting rate
gen_fx <- function(days) {
  base <- c(USD = 1, EUR = 0.92, BRL = 5.4, NOK = 10.6, GBP = 0.79, NGN = 1550)
  out <- lapply(names(base), function(cc) {
    vol <- if (cc == "USD") 0 else 0.004
    data.frame(
      rate_date = days,
      currency = cc,
      units_per_usd = round(base[[cc]] * exp(cumsum(rnorm(length(days), 0, vol))), 6),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, out)
}


gen_transactions <- function(emp, cards, assign, projects, fx) {
  # one row per card per month, each row becomes one csv file
  files <- cards[rep(seq_len(nrow(cards)), each = n_months), ]
  files$month_start <- rep(months[1:n_months], times = nrow(cards))
  files$month_end <- rep(months[2:(n_months + 1)] - 1, times = nrow(cards))
  
  # split the monthly charge volume over the employee's cards
  # about 10% of card months have no activity
  ncard <- table(cards$employee_id)
  lvl <- emp$travel_level[match(files$employee_id, emp$employee_id)]
  lam <- lvl / as.numeric(ncard[files$employee_id])
  files$n_tx <- ifelse(runif(nrow(files)) < 0.9, rpois(nrow(files), lam), 0)
  files <- files[files$n_tx > 0, ]
  
  # trip currency for the month comes from one of the employee's client projects
  proj_ccy <- clients$currency[match(projects$client_id[match(assign$project_id, projects$project_id)],
                                     clients$client_id)]
  emp_ccy <- split(proj_ccy, assign$employee_id)
  files$trip_ccy <- vapply(emp_ccy[files$employee_id],
                           function(x) x[sample.int(length(x), 1)], character(1))
  
  # N is the total number of charges; f holds, for every charge, the row of
  # the file it belongs to, so files$...[f] gives each charge its file's
  # month, card and trip currency without a loop
  N <- sum(files$n_tx)
  f <- rep(seq_len(nrow(files)), files$n_tx)
  # random day inside the file's month
  span <- as.integer(files$month_end - files$month_start) + 1
  tx_date <- files$month_start[f] + floor(runif(N) * span[f])
  
  # sc is the row in cats (the subcategory) picked for each charge
  sc <- sample(nrow(cats), N, replace = TRUE, prob = cats$weight)
  ccy <- ifelse(runif(N) < cats$home_share[sc], "USD", files$trip_ccy[f])
  usd <- rlnorm(N, log(cats$median_usd[sc]), cats$sdlog[sc])
  
  desc <- character(N)
  for (i in seq_len(nrow(cats))) {
    idx <- which(sc == i)
    desc[idx] <- sample(merchants[[i]], length(idx), replace = TRUE)
  }
  
  # look up the rate for each charge's date and currency in one match()
  rate <- fx$units_per_usd[match(paste(tx_date, ccy), paste(fx$rate_date, fx$currency))]
  
  tx <- data.frame(
    file_id = f,
    tx_date = tx_date,
    description = desc,
    amount = -round(usd * rate, 2),
    category = cats$category[sc],
    subcategory = cats$subcategory[sc],
    currency = ccy,
    billable = ifelse(runif(N) < cats$billable_p[sc], "Y", "N"),
    stringsAsFactors = FALSE
  )
  
  # 1.5% of charges get refunded a few days later in the same statement
  r <- sample(N, round(N * 0.015))
  ref <- tx[r, ]
  ref$amount <- -ref$amount
  ref$tx_date <- pmin(ref$tx_date + sample(1:6, length(r), replace = TRUE),
                      files$month_end[ref$file_id])
  ref$description <- paste(ref$description, "CREDIT")
  
  # 0.4% exact double postings, the intake program has to catch these
  d <- sample(N, round(N * 0.004))
  
  list(files = files, tx = rbind(tx, ref, tx[d, ]))
}


# each bank exports dates and currency labels differently
write_intake_files <- function(files, tx, emp) {
  date_fmt <- c("American Express" = "%m/%d/%Y", "Citi Platinum" = "%Y-%m-%d",
                "Chase Sapphire" = "%m/%d/%Y", "Barclays" = "%d/%m/%Y")
  amex_label <- c(USD = "US$", EUR = "Euro", BRL = "BRL", NOK = "NOK", GBP = "GBP", NGN = "NGN")
  
  e <- match(files$employee_id, emp$employee_id)
  mon <- toupper(month.abb[as.integer(format(files$month_start, "%m"))])
  fname <- sprintf("%s, %s %s %s -- %s.csv", emp$last_name[e], emp$first_name[e],
                   mon, format(files$month_start, "%Y"), files$bank)
  
  rows <- split(seq_len(nrow(tx)), tx$file_id)
  for (k in names(rows)) {
    i <- as.integer(k)
    t <- tx[rows[[k]], ]
    t <- t[order(t$tx_date), ]
    bank <- files$bank[i]
    cur <- if (bank == "American Express") unname(amex_label[t$currency]) else t$currency
    
    out <- data.frame(
      Date = format(t$tx_date, date_fmt[[bank]]),
      Description = t$description,
      Amount = sprintf("%.2f", t$amount),
      Card = bank,
      Category = t$category,
      Subcategory = t$subcategory,
      Currency = cur,
      Billable = t$billable,
      stringsAsFactors = FALSE
    )
    write.csv(out, file.path(intake_dir, fname[i]), row.names = FALSE)
  }
  length(rows)
}


# Main ----
t0 <- Sys.time()

projects <- gen_projects(clients)
employees <- gen_employees(n_employees)
assignments <- gen_assignments(employees, projects)
cards <- gen_cards(employees)
fx <- gen_fx(all_days)

gen <- gen_transactions(employees, cards, assignments, projects, fx)
n_files <- write_intake_files(gen$files, gen$tx, employees)

write.csv(clients, file.path(master_dir, "clients.csv"), row.names = FALSE)
write.csv(projects, file.path(master_dir, "projects.csv"), row.names = FALSE)
write.csv(employees, file.path(master_dir, "employees.csv"), row.names = FALSE)
write.csv(assignments, file.path(master_dir, "assignments.csv"), row.names = FALSE)
write.csv(cards, file.path(master_dir, "cards.csv"), row.names = FALSE)
write.csv(fx, file.path(master_dir, "fx_rates.csv"), row.names = FALSE)
write.csv(cats[, c("category", "subcategory")], file.path(master_dir, "categories.csv"),
          row.names = FALSE)

cat("employees:", nrow(employees), " projects:", nrow(projects), " cards:", nrow(cards), "\n")
cat("csv files:", n_files, " transactions:", nrow(gen$tx), "\n")
cat("time:", round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1), "sec\n")