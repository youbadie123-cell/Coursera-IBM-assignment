install.packages(c("httr", "rvest", "dplyr", "stringr", "readr"))
library(httr)
library(rvest)
library(dplyr)
library(stringr)
library(readr)
url <- "https://en.wikipedia.org/wiki/COVID-19_testing_by_country"

response <- GET(url)
status_code(response)
html_page <- read_html(response)

tables <- html_page %>% html_table(fill = TRUE)

length(tables)
url <- "https://en.wikipedia.org/wiki/COVID-19_testing"
response <- GET(url)
status_code(response)
html_page <- read_html(response)

tables <- html_page %>% html_table(fill = TRUE)
covid_table <- tables[[1]]
head(covid_table)

colnames(covid_table) <- c(
  "Country",
  "TotalTests",
  "TestsPerMillion",
  "Population",
  "ConfirmedCases",
  "ConfirmedDeaths",
  "Ref"
)
covid_table <- covid_table %>%
  mutate(
    TotalTests = as.numeric(gsub(",", "", TotalTests)),
    TestsPerMillion = as.numeric(gsub(",", "", TestsPerMillion)),
    Population = as.numeric(gsub(",", "", Population)),
    ConfirmedCases = as.numeric(gsub(",", "", ConfirmedCases))
  )

colnames(covid_table)
covid_table <- covid_table %>%
  rename(
    Country = `Country or region`,
    TotalTests = `Total tests`,
    TestsPerMillion = `Tests per million`,
    Population = Population,
    ConfirmedCases = `Confirmed cases`,
    ConfirmedDeaths = `Confirmed deaths`
  )
head(covid_table)
colnames(covid_table)

html_page <- read_html(url)

tables <- html_page %>% html_table(fill = TRUE)

# show table index + dimensions
data.frame(
  idx = seq_along(tables),
  nrow = sapply(tables, nrow),
  ncol = sapply(tables, ncol)
) %>% print(n = 50)
# score tables by whether their column names mention tests/cases/population
score_table <- function(tb){
  nm <- tolower(paste(colnames(tb), collapse = " "))
  score <- 0
  if (str_detect(nm, "test")) score <- score + 1
  if (str_detect(nm, "case")) score <- score + 1
  if (str_detect(nm, "population|pop\\b")) score <- score + 1
  if (ncol(tb) >= 5) score <- score + 1
  score
}

# Check first to confirm it's the right table
dim(covid_table)
colnames(covid_table)
html_page <- read_html(url)
tables <- html_page %>% html_table(fill = TRUE)

data.frame(
  idx = seq_along(tables),
  nrow = sapply(tables, nrow),
  ncol = sap
  covid_table <- tables[[X]]
  dim(covid_table)
  colnames(covid_table)
  head(covid_table)
  
  
  data.frame(
    idx = seq_along(tables),
    nrow = sapply(tables, nrow),
    ncol = sapply(tables, ncol)
  ) %>% print(n = 50)
  data.frame(
    idx = seq_along(tables),
    nrow = sapply(tables, nrow),
    ncol = sapply(tables, ncol)
  )
  covid_table <- tables[[2]]
  dim(covid_table)
  colnames(covid_table)
  
  lapply(cand_idx, function(i) list(i=i, dim=dim(tables[[i]]), names=colnames(tables[[i]])))
  
  # Extract all tables from the already-loaded page
  html_page <- read_html(url)
  tables <- html_page %>% html_table(fill = TRUE)
  
  # Pick the correct COVID testing table by its content (not by guessing index)
  is_candidate <- function(tb){
    nm <- tolower(paste(colnames(tb), collapse = " "))
    (str_detect(nm, "country|territor|region") &&
        (str_detect(nm, "test") || str_detect(nm, "case") || str_detect(nm, "population")) &&
        ncol(tb) >= 5 &&
        nrow(tb) >= 50)
  }
  
  cand_idx <- which(sapply(tables, is_candidate))
  cand_idx   # shows matching table index/indices
  
  # Select the first matching table
  covid_table <- tables[[cand_idx[1]]]
  
  # Quick check
  dim(covid_table)
  colnames(covid_table)
  head(covid_table)
  wiki_tables <- html_page %>% html_elements("table.wikitable") %>% html_table(fill = TRUE)
  
  cand_idx <- which(sapply(wiki_tables, is_candidate))
  cand_idx
  
  covid_table <- wiki_tables[[cand_idx[1]]]
  
  dim(covid_table)
  colnames(covid_table)
  head(covid_table)
  wiki_tables <- html_page %>% html_elements("table.wikitable") %>% html_table(fill = TRUE)
  
  cand_idx <- which(sapply(wiki_tables, is_candidate))
  cand_idx
  
  covid_table <- wiki_tables[[cand_idx[1]]]
  
  dim(covid_table)
  colnames(covid_table)
  head(covid_table)
  colnames(covid_table)
  
  covid_table <- covid_table %>%
    rename(
      Country = `Country or region`,
      Date = `Date[a]`,
      TotalTests = Tested,
      Units = `Units[b]`,
      ConfirmedCases = `Confirmed(cases)`,
      PositivityPct = `Confirmed /tested,%`,
      TestedPopPct = `Tested /population,%`,
      ConfirmedPopPct = `Confirmed /population,%`,
      Ref = `Ref.`
    )
  to_num <- function(x){
    x <- gsub(",", "", x)
    x <- gsub("%", "", x)
    suppressWarnings(as.numeric(x))
  }
  
  covid_table <- covid_table %>%
    mutate(
      TotalTests = to_num(TotalTests),
      ConfirmedCases = to_num(ConfirmedCases),
      PositivityPct = to_num(PositivityPct),
      TestedPopPct = to_num(TestedPopPct),
      ConfirmedPopPct = to_num(ConfirmedPopPct)
    )
  to_num <- function(x){
    x <- gsub(",", "", x)
    x <- gsub("%", "", x)
    suppressWarnings(as.numeric(x))
  }
  covid_table <- covid_table %>%
    mutate(
      TotalTests = to_num(TotalTests),
      ConfirmedCases = to_num(ConfirmedCases),
      PositivityPct = to_num(PositivityPct),
      TestedPopPct = to_num(TestedPopPct),
      ConfirmedPopPct = to_num(ConfirmedPopPct)
    )
  str(covid_table)
  covid_subset <- covid_table %>%
    select(Country, TotalTests, ConfirmedCases, PositivityPct, TestedPopPct, ConfirmedPopPct)
  
  head(covid_subset)
  covid_subset <- covid_table %>%
    select(
      Country,
      TotalTests,
      ConfirmedCases,
      PositivityPct,
      TestedPopPct,
      ConfirmedPopPct
    )
  head(covid_subset)
  world_positive_ratio <- sum(covid_subset$ConfirmedCases, na.rm = TRUE) /
    sum(covid_subset$TotalTests, na.rm = TRUE)
  
  world_positive_ratio
  world_positive_ratio <- sum(covid_subset$ConfirmedCases, na.rm = TRUE) /
    sum(covid_subset$TotalTests, na.rm = TRUE)
  world_positive_ratio
  sorted_countries <- covid_subset %>%
    filter(!is.na(TotalTests)) %>%
    arrange(Country) %>%
    pull(Country)
  
  sorted_countries
  pattern <- "United"
  
  pattern_countries <- covid_subset %>%
    filter(str_detect(Country, pattern)) %>%
    pull(Country)
  
  pattern_countries
  pattern <- "United"
  pattern_countries <- covid_subset %>%
    filter(str_detect(Country, pattern)) %>%
    pull(Country)
  
  pattern_countries
  c1 <- "Germany"
  c2 <- "United States"
  
  two_countries <- covid_subset %>%
    filter(Country %in% c(c1, c2))
  
  two_countries
  two_countries %>%
    select(Country, ConfirmedPopPct) %>%
    arrange(desc(ConfirmedPopPct))
  threshold <- 1
  
  low_ratio_countries <- covid_subset %>%
    filter(!is.na(ConfirmedPopPct)) %>%
    filter(ConfirmedPopPct < threshold) %>%
    arrange(ConfirmedPopPct)
  
  low_ratio_countries
  
  
