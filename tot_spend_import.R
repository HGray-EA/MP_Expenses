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

# ---- Clean -------------------------------------------------------------------------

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






# Columns were renamed between years (e.g. in the FY22/23 onward files), so coalesce
# each set of old names into one consistent name before analysing as a time series.


# Rename columns with their previous name(s) 
vars <- list(
  m_ps_name        = c("m_ps_name", "m_ps_name_2"),
  constituency     = c("constituency", "constituency_since_5_july_2024", "previous_constituency"),
  office_budget    = c("office_budget", "office_maximum_budget_available"),
  staffing_budget  = c("staffing_budget", "staffing_maximum_budget_available"),
  accom_budget     = c("accommodation_budget", "accommodation_maximum_budget_available"),
  windup_budget    = c("winding_up_budget", "wind_up_maximum_budget_available"),
  windup_spend     = c("winding_up_spend", "wind_up_spend"),
  windup_remaining = c("remaining_winding_up_budget", "remaining_wind_up_budget"),
  travel_spend     = c("travel_and_subsistence_spend", "travel_and_subsistence_uncapped"),
  other_spend      = c("other_costs_spend", "other_costs_uncapped")
)


# Revisit this - can I think of something better than remove text notes in numeric columns? llm to capture these nuances?

# parse_money(): turn money text into numbers.
# Drops bracketed notes first ("-£352.26 (MP has agreed ... 2014-15 budget)"), then keeps only
# digits, "." and "-": "-£1,234.56" -> -1234.56; "n/a" / "Uncapped" -> NA.
parse_money <- function(x) {
                    x <- gsub("\\([^)]*\\)", "", as.character(x))
                    as.numeric(gsub("[^0-9.-]", "", x))
}



# coalesce_all(): combine each set of renamed columns into one, then convert money columns
# with parse_money(). Columns in text_cols stay as text.
coalesce_all <- function(dat, mapping, text_cols = c("m_ps_name", "constituency")) {
  dat <- as_tibble(dat)

  for (new_name in names(mapping)) {
    old_names <- intersect(mapping[[new_name]], names(dat))

    if (length(old_names) == 0) {
      message("Skipped ", new_name, ": none of its columns were found")
      next
    }

    dat[old_names] <- lapply(dat[old_names], as.character)     # same type so coalesce can combine
    dat[[new_name]] <- do.call(coalesce, dat[old_names])
    dat <- dat |> select(-any_of(setdiff(old_names, new_name)))

    if (!new_name %in% text_cols) {
      dat[[new_name]] <- parse_money(dat[[new_name]])
    }
  }
  dat
}

total_spend <- total_spend |> coalesce_all(vars)

# --- Remaining money columns (everything was read as text) -------------------------
# In 2013/14 some "remaining" values carry a note on how an overspend was dealt with
# ("MP has agreed to repay this cost" / "...offset this by reducing spend in the 2014-15 budget").
# Keep it before parsing the number.
note <- function(x) str_match(x, "\\(([^)]*)\\)")[, 2]
total_spend <- total_spend |>
  mutate(overspend_note = coalesce(note(remaining_office_budget),
                                   note(remaining_staffing_budget),
                                   note(remaining_accommodation_budget)))

total_spend <- total_spend |>
  mutate(
    across(c(office_spend, staffing_spend, accommodation_spend,
             starts_with("remaining_"), starts_with("start_up_"),
             overall_total_spend_for_this_financial_year), parse_money),
    p_id = as.integer(p_id)
  )

# --- Drop columns that never hold real values ------------------------------------
total_spend <- total_spend |>
  select(-travel_and_subsistence_maximum_budget_available,   # "uncapped", "0" or blank
         -other_costs_maximum_budget_available,              # "uncapped", "0" or blank
         -subtotal_of_office_running_costs,
         -subtotal_of_other_parliamentary_costs)

# --- Own total (published total stops after 2021/22) -----------------------------
total_spend <- total_spend |>
  mutate(total_spend_calc = rowSums(pick(office_spend, staffing_spend, accommodation_spend,
                                         windup_spend, start_up_spend, travel_spend, other_spend),
                                    na.rm = TRUE)) |>
  rename(published_total = overall_total_spend_for_this_financial_year) |>
  relocate(financial_year, p_id, m_ps_name, constituency)