library(pacman)
p_load(tidyverse,
       rvest,
       data.table,
       janitor,
       readr,
       magrittr)

page_url <- "https://www.theipsa.org.uk/mp-staffing-business-costs/annual-publications"
page     <- read_html(page_url)

# links in the section under the "Total spend" heading
links <- page |>
  html_elements(xpath = "//*[self::h2 or self::h3][contains(., 'Total spend')]/following::a[contains(., 'Total spend data')]")

hrefs <- url_absolute(html_attr(links, "href"), page_url)
years <- sub("_", "-", sub(".*year=(\\d{2}_\\d{2}).*", "\\1", hrefs))   # "25-26"
print(years)   # visual check

# download each file to disk, then read
dir.create("raw", showWarnings = FALSE)
files <- file.path("raw", paste0("total_spend_", years, ".csv"))
for (i in seq_along(hrefs)) if (!file.exists(files[i])) {
  download.file(hrefs[i], files[i], mode = "wb", quiet = TRUE); Sys.sleep(1)
}

# Read every column as text so nothing is guessed differently between years,
# and replace N/A with missing.
read_ipsa <- function(f) {
  fread(f, colClasses = "character", na.strings = c("", "NA", "N/A", "n/a"), encoding = "UTF-8")
}

total_spend <- rbindlist(setNames(lapply(files, read_ipsa), years),
                         use.names = TRUE, fill = TRUE, idcol = "financial_year")

setnames(total_spend, make_clean_names(names(total_spend)))
total_spend <- as_tibble(total_spend)          # tibble from here on: dplyr syntax only

# Check load of all .csvs
total_spend |> count(financial_year)


## Clean

# Every budget has a "Reason for budget set" column after it. clean_names() numbers
# them by position, and 2011/12-2016/17 have an extra start-up block that shifts the rest.
start_up_years <- c("11-12", "12-13", "13-14", "14-15", "15-16", "16-17")

total_spend <- total_spend |>
                            mutate(
                              has_startup     = financial_year %in% start_up_years,
                              office_reason   = reason_for_budget_set,
                              staffing_reason = reason_for_budget_set_2,
                              startup_reason  = if_else(has_startup, reason_for_budget_set_3, NA),
                              windup_reason   = if_else(has_startup, reason_for_budget_set_4, reason_for_budget_set_3),
                              accom_reason    = if_else(has_startup, reason_for_budget_set_5, reason_for_budget_set_4)
                            ) |>
                            select(-starts_with("reason_for_budget_set"), -has_startup)