# ============================================================
# scrape-measures.R
# HW 06: Scraping ballot measure campaign finance data
# ============================================================
# Fill in each blank marked with ___
# ============================================================

# 1. Load packages --------------------------------------------
library(tidyverse)
library(robotstxt)
library(rvest)

# 2. Check that we're allowed to scrape this site --------------
paths_allowed("https://ballotpedia.org")

# 3. Write a function that scrapes ONE year's page -------------
# The page has TWO tables that share identical columns (one for
# citizen-initiated measures, one for legislative/other referred
# measures) - use SelectorGadget to find the CSS selector that
# matches BOTH of them, then combine the two tables into one.
scrape_measures <- function(url, html_source = url) {

  page <- read_html(html_source)

  # This selector should match BOTH tables on the page
  tables <- page %>%
    html_elements("#hono-css + .bp-flex-table-wrapper table") %>%
    html_table()

  # tables is a list of 2 data frames (identical columns) -
  # stack them into one data frame
  df <- bind_rows(tables)

  df <- df %>%
    rename(
      measure    = `Ballot Measure`,
      total      = `Total Contributions`,
      support = `Support Contributions`,
      opposition = `Opposition Contributions`,
      outcome    = Outcome
    ) %>%
    mutate(
      # The year isn't a column on the page - it's embedded in the
      # URL instead (e.g. ".../Ballot_measure_campaign_finance,_2024").
      # Use str_sub() to grab the last 4 characters of the url.
      year = str_sub(url, -4, -1)
    )

  df
}

# 4. Test your function on a few years --------------------------
url_2024 <- "https://ballotpedia.org/Ballot_measure_campaign_finance,_2024"
url_2020 <- "https://ballotpedia.org/Ballot_measure_campaign_finance,_2020"
url_2016 <- "https://ballotpedia.org/Ballot_measure_campaign_finance,_2016"

scrape_measures(url_2024)
scrape_measures(url_2020)
scrape_measures(url_2016)
# Does the output look right? Check: measure, total, support,
# opposition, outcome, and year columns should all be present.

# 5. Build the vector of ALL years we want ------------------------
# Ballot measures are decided in general elections, so this page
# only exists for even years, and the URL naming pattern used here
# is only consistent starting in 2016 (earlier years use a
# different naming pattern on the site, so we won't include them).
years <- c(2016, 2018, 2020, 2022, 2024)

urls <- paste0(
  "https://ballotpedia.org/Ballot_measure_campaign_finance,_",
  years
)

# 6. Scrape all years with map_dfr() ------------------------------
html_files <- paste0("ballot-", years, "-copy.html")
measures_all <- map2_dfr(urls, html_files, scrape_measures)
# 7. Check your work -----------------------------------------------
nrow(measures_all)   # should be several hundred rows
head(measures_all)

# 8. Save your data --------------------------------------------------
# Hint: this creates the data folder if it doesn't already exist
dir.create("data", showWarnings = FALSE)
write_csv(measures_all, "data/measures-all.csv")
