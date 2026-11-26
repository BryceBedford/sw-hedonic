# Build the parcel-level dataset for Southwest DC residential properties.
#
# In:  DC Open Data extracts in data/raw/ (see data/raw/README.md)
#      ACS 2017 tract estimates in data/acs2017.csv
# Out: output/sw_hedonic_data.csv, summary statistics, correlation table

library(tidyverse)
library(sf)
library(fixest)
library(modelsummary)

dir.create("output", showWarnings = FALSE)

# Open Data file names change with each download, so match on part of the name
find_file <- function(pattern, dir = "data/raw") {
  f <- list.files(dir, pattern = pattern, full.names = TRUE, ignore.case = TRUE)
  if (length(f) != 1) {
    stop("expected one file matching '", pattern, "' in ", dir, ", found ", length(f))
  }
  f
}

files <- list(
  its     = find_file("^Integrated_Tax.*\\.csv$"),
  res     = find_file("^Computer_Assisted.*Residential.*\\.csv$"),
  condo   = find_file("^CONDOMINIUM.*\\.csv$"),
  address = find_file("^Address_Points.*\\.csv$"),
  metro   = find_file("^Metro_Station.*\\.csv$"),
  tracts  = find_file("^Census_Tracts.*\\.geojson$")
)

use_codes <- c(RRSF  = 11,   # row, single family
               RDSF  = 12,   # detached, single family (base category)
               RSDSF = 13,   # semi-detached, single family
               RCH   = 16,   # condo, horizontal
               RCV   = 17,   # condo, vertical
               RCG   = 18)   # condo, garage

assessment_year     <- 2026
homestead_deduction <- 91950
residential_rate    <- 0.0085


# Tax records ----
# read everything as character first; readr's type guessing on the 200 MB
# extract turned USECODE into NA for a lot of rows

parcels <- read_csv(
  files$its,
  col_select = c(SSL, USECODE, LANDAREA, PREMISEADD, NEWLAND, NEWTOTAL,
                 QDRNTNAME, HSTDCODE, TAXRATE, ANNUALTAX),
  col_types = cols(.default = col_character())
) |>
  mutate(across(c(USECODE, LANDAREA, NEWLAND, NEWTOTAL, TAXRATE, ANNUALTAX), as.numeric),
         QDRNTNAME = str_to_upper(str_trim(QDRNTNAME)),
         SSL       = str_squish(SSL)) |>
  filter(QDRNTNAME == "SW", USECODE %in% use_codes)

message("SW residential parcels: ", nrow(parcels))   # 4,550


# Structural characteristics (CAMA) ----
# houses are in the residential file, condo units in the condominium file

read_cama <- function(path) {
  read_csv(path, col_types = cols(.default = col_character())) |>
    transmute(SSL       = str_squish(SSL),
              BLDG_NUM  = as.numeric(BLDG_NUM),
              BEDRM     = as.numeric(BEDRM),
              BATHRM    = as.numeric(BATHRM),
              HF_BATHRM = as.numeric(HF_BATHRM),
              EYB       = as.numeric(EYB))
}

cama <- bind_rows(read_cama(files$res), read_cama(files$condo)) |>
  arrange(SSL, BLDG_NUM) |>
  distinct(SSL, .keep_all = TRUE) |>   # keep the main building on each lot
  select(-BLDG_NUM)

parcels <- left_join(parcels, cama, by = "SSL")


# Geocoding ----
# match premise addresses to DC's Master Address Repository points; anything
# that doesn't match exactly gets the centroid of its square

clean_address <- function(x) {
  x <- str_to_upper(coalesce(x, ""))
  x <- str_remove(x, "\\s*#.*$")                  # unit number
  x <- str_remove(x, "\\s+WASHINGTON\\s+DC.*$")
  x <- str_replace_all(x, c("\\bSTREET\\b" = "ST",  "\\bAVENUE\\b"  = "AVE",
                            "\\bPLACE\\b"  = "PL",  "\\bTERRACE\\b" = "TER",
                            "\\bCOURT\\b"  = "CT",  "\\bDRIVE\\b"   = "DR",
                            "\\bROAD\\b"   = "RD",  "\\bCIRCLE\\b"  = "CIR",
                            "\\bLANE\\b"   = "LN",  "\\bPLAZA\\b"   = "PLZ"))
  str_squish(x)
}

address_points <- read_csv(
  files$address,
  col_select = c(ADDRESS, SQUARE, LATITUDE, LONGITUDE),
  col_types  = cols(ADDRESS = "c", SQUARE = "c", LATITUDE = "d", LONGITUDE = "d")
) |>
  filter(!is.na(ADDRESS), !is.na(LATITUDE)) |>
  mutate(addr_key = clean_address(ADDRESS),
         square   = str_pad(str_trim(SQUARE), 4, pad = "0"))

coords_by_address <- address_points |>
  group_by(addr_key) |>
  summarise(lat_addr = mean(LATITUDE), lon_addr = mean(LONGITUDE))

coords_by_square <- address_points |>
  group_by(square) |>
  summarise(lat_sq = mean(LATITUDE), lon_sq = mean(LONGITUDE))

parcels <- parcels |>
  mutate(addr_key = clean_address(PREMISEADD),
         square   = str_sub(SSL, 1, 4)) |>
  left_join(coords_by_address, by = "addr_key") |>
  left_join(coords_by_square,  by = "square") |>
  mutate(geocode   = if_else(!is.na(lat_addr), "address", "square"),
         LATITUDE  = coalesce(lat_addr, lat_sq),
         LONGITUDE = coalesce(lon_addr, lon_sq)) |>
  select(-lat_addr, -lon_addr, -lat_sq, -lon_sq)

print(count(parcels, geocode))   # 4,464 address / 86 square


# Census tracts ----
# 2010 boundaries, to line up with the ACS 2017 5-year release

tracts <- st_read(files$tracts, quiet = TRUE) |>
  st_transform(4326)

parcels <- parcels |>
  st_as_sf(coords = c("LONGITUDE", "LATITUDE"), crs = 4326,
           remove = FALSE, na.fail = FALSE) |>
  st_join(select(tracts, TRACT), join = st_within) |>
  st_drop_geometry() |>
  distinct(SSL, .keep_all = TRUE)

if (file.exists("data/acs2017.csv")) {
  tract_vars   <- read_csv("data/acs2017.csv", col_types = cols(TRACT = "c"))
  tract_source <- "ACS 2017 5-year estimates"
} else {
  # fallback: 2010 census counts and 2015 IRS income from the tract file
  tract_vars <- tracts |>
    st_drop_geometry() |>
    transmute(TRACT,
              PBP = 100 * P0010004 / P0010001,
              PHP = 100 * P0020002 / P0010001,
              MHI = FAGI_MEDIAN_2015)
  tract_source <- "2010 Census (race) and 2015 IRS median AGI (income)"
}

parcels <- left_join(parcels, tract_vars, by = "TRACT")


# Distance to Metro ----

metro <- read_csv(files$metro, col_types = cols(.default = "c")) |>
  mutate(X = as.numeric(X), Y = as.numeric(Y)) |>
  filter(!is.na(X), !is.na(Y)) |>
  st_as_sf(coords = c("X", "Y"), crs = 3857) |>   # file is in web mercator
  st_transform(4326)

dist_m <- st_distance(
  st_as_sf(parcels, coords = c("LONGITUDE", "LATITUDE"), crs = 4326, na.fail = FALSE),
  metro
)

parcels <- parcels |>
  mutate(DMS          = apply(dist_m, 1, min) / 1609.344,   # meters to miles
         near_station = str_remove(metro$NAME[apply(dist_m, 1, which.min)], " ELEVATOR"))


# Model variables ----

parcels <- parcels |>
  mutate(EYB = if_else(EYB > 1700, EYB, NA_real_)) |>
  # garage units have no EYB of their own; borrow from the building, then the square
  group_by(addr_key) |>
  mutate(EYB = coalesce(EYB, median(EYB, na.rm = TRUE))) |>
  group_by(square) |>
  mutate(EYB = coalesce(EYB, median(EYB, na.rm = TRUE))) |>
  ungroup() |>
  mutate(
    across(c(BEDRM, BATHRM, HF_BATHRM), ~ if_else(USECODE == use_codes["RCG"], 0, .x)),
    BEDS      = BEDRM,
    BATHS     = coalesce(BATHRM, 0) + 0.5 * coalesce(HF_BATHRM, 0),
    AOP       = assessment_year - EYB,
    HOMESTEAD = as.integer(!is.na(HSTDCODE)),
    RRSF      = as.integer(USECODE == use_codes["RRSF"]),
    RDSF      = as.integer(USECODE == use_codes["RDSF"]),
    RSDSF     = as.integer(USECODE == use_codes["RSDSF"]),
    RCH       = as.integer(USECODE == use_codes["RCH"]),
    RCV       = as.integer(USECODE == use_codes["RCV"]),
    RCG       = as.integer(USECODE == use_codes["RCG"]),
    lnP         = log(NEWTOTAL),
    lnLAND_AREA = log(na_if(LANDAREA, 0)),
    lnLAND_VAL  = log(na_if(NEWLAND, 0)),
    # property tax payment: ANNUALTAX, or (value - homestead deduction) x 0.85% when it's zero
    PTP_imputed = is.na(ANNUALTAX) | ANNUALTAX <= 0,
    PTP         = if_else(PTP_imputed,
                          pmax(NEWTOTAL - homestead_deduction, 0) * residential_rate,
                          ANNUALTAX),
    lnPTP       = log(na_if(PTP, 0)),
    lnPTP_rate  = log(TAXRATE / 100 * NEWTOTAL),
    lnMHI       = log(MHI)
  )

write_csv(parcels, "output/sw_hedonic_data.csv")


# Descriptives ----

datasummary(
  (`Assessed value ($)` = NEWTOTAL) + (`ln Value` = lnP) +
    (`ln Land area` = lnLAND_AREA) + (`Bedrooms` = BEDS) +
    (`Bathrooms` = BATHS) + (`Age (years)` = AOP) +
    (`Homestead` = HOMESTEAD) + (`Row` = RRSF) + (`Detached` = RDSF) +
    (`Semi-detached` = RSDSF) + (`Condo, horizontal` = RCH) +
    (`Condo, vertical` = RCV) + (`Condo, garage` = RCG) +
    (`Miles to Metro` = DMS) + (`Median income ($)` = MHI) +
    (`% Black` = PBP) + (`% Hispanic` = PHP) ~
    N + Mean + SD + Min + Max,
  data   = parcels,
  title  = "Summary statistics, SW DC residential parcels",
  output = "output/table1_summary_statistics.html"
)

corr_vars <- c("ln Price" = "lnP", "ln Land area" = "lnLAND_AREA",
               "Bedrooms" = "BEDS", "Bathrooms" = "BATHS", "Age" = "AOP",
               "Distance to Metro" = "DMS", "ln MHI" = "lnMHI",
               "% Black" = "PBP", "% Hispanic" = "PHP", "ln PTP" = "lnPTP")

corr_matrix <- parcels |>
  drop_na(lnP, lnLAND_AREA, BEDS, BATHS, AOP, DMS, lnMHI, PBP, PHP) |>
  select(all_of(corr_vars)) |>
  cor(use = "pairwise.complete.obs") |>
  round(2)

corr_matrix[upper.tri(corr_matrix)] <- NA
print(corr_matrix, na.print = "")
write.csv(corr_matrix, "output/table1b_correlations.csv", na = "")
