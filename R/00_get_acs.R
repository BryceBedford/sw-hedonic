# Pull 2017 ACS 5-year tract estimates for DC from the Census API.
#
# data/acs2017.csv is already in the repo, so this only needs to be rerun to
# rebuild it. Requires a free API key (https://api.census.gov/data/key_signup.html)
# saved in ~/.Renviron as CENSUS_API_KEY=your_key

library(tidyverse)
library(jsonlite)

key <- Sys.getenv("CENSUS_API_KEY")
if (key == "") stop("CENSUS_API_KEY is not set (add it to ~/.Renviron and restart R)")

# total population, Black alone, Hispanic or Latino, median household income
vars <- c("B02001_001E", "B02001_003E", "B03002_012E", "B19013_001E")

url <- paste0("https://api.census.gov/data/2017/acs/acs5?get=NAME,",
              paste(vars, collapse = ","),
              "&for=tract:*&in=state:11&key=", key)

raw <- fromJSON(url)
acs <- as.data.frame(raw[-1, ], stringsAsFactors = FALSE)
names(acs) <- raw[1, ]

acs |>
  mutate(across(all_of(vars), as.numeric)) |>
  transmute(TRACT = tract,
            PBP   = 100 * B02001_003E / B02001_001E,
            PHP   = 100 * B03002_012E / B02001_001E,
            MHI   = na_if(B19013_001E, -666666666)) |>   # census missing-value code
  write_csv("data/acs2017.csv")
