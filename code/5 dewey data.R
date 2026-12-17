##########################################
# the purpose of this is to merge the dewey data with trac
# for now this is trac data
# last modified by casey mcnichols
# last modified on 12.1.26
##########################################

# loading packages -----------------------------
# download and loading specific 
library('keyring')    # storing my API key
library('devtools') # to get the dewey package 
#devtools::install_github("Dewey-Data/deweydatar")
library('deweydatar') # for download
library('deweyr') # for download
library('DBI') # database connections
library('duckdb') # query Parquet with SQL (filter before load)
library('arrow') # filtering 

# data manipulation 
library('stringr')
library('tidyr')
library('dplyr')
library('lubridate')
library('vtable')
library('sf')
library('zoo')
library('data.table') 

# prerecs -----------------------------
#* load api ------------------
api_key <- key_get(service = "dewey", username = "casemcnich")

#* setting the working directory -----------------------
setwd("C:/Users/casem/Box/immigration_enforcement")

# downloads -----------------
# safegraph
# download_dewey(
#  api_key = api_key,
#  folder_id = "https://api.deweydata.io/api/v1/external/data/prj_38wd7r98__cdst_b4wirxzskduijy6q",
#  download_path = "C:/Users/casem/Box/immigration_enforcement/data"
# )

# advan
# download_dewey(
#  api_key = api_key,
#  folder_id = "https://api.deweydata.io/api/v1/external/data/prj_38wd7r98__fldr_fj8h3vikdjgfm9vvj",
#  download_path = "C:/Users/casem/Box/immigration_enforcement/data"
# )

# advan crosswalk
# download_dewey(
#  api_key = api_key,
#  folder_id = "https://api.deweydata.io/api/v1/external/data/prj_38wd7r98__fldr_r9ii66ei6xne4guyu",
#  download_path = "C:/Users/casem/Box/immigration_enforcement/data"
# )

# load the data --------------------------------
rm(list = ls())   # remove all objects from the environment
gc()              # garbage collect

#* paths -----------------------------
base_path      <- "C:/Users/casem/Box/immigration_enforcement/data"
crosswalk_path <- file.path(base_path, "crosswalk")
safegraph_path <- file.path(base_path, "filtered-to-us")
veraset_path   <- file.path(base_path, "weekly-patterns-plus")

# check what is actually in the safegraph folder
fs <- list.files(safegraph_path, full.names = TRUE, pattern = "parquet$")
info <- file.info(fs)
data.frame(file = basename(fs), mb = round(info$size / 1e6, 1))
length(fs)

#* connect to duckdb -----------------------------
# memory_limit: roughly half your RAM, so R keeps some for itself
con <- dbConnect(duckdb())
dbExecute(con, "SET memory_limit = '6GB'")
dbExecute(con, "SET temp_directory = 'C:/duck_tmp'")   # spill folder, kept off Box

#* open places -----------------------------
# duckdb filters first, so only restaurant rows come into R
safegraph <- dbGetQuery(con, sprintf("
  SELECT *
  FROM read_parquet('%s/*.parquet')
  WHERE CAST(NAICS_CODE AS VARCHAR) IN ('722513', '722511')",
                                     safegraph_path))
#* open crosswalk -----------------------------
crosswalk <- dbGetQuery(con, sprintf(
  "SELECT * FROM read_parquet('%s/*.parquet')", crosswalk_path))

#* open veraset -----------------------------
#   VISITS_BY_DAY, VISITS_BY_EACH_HOUR, VISITOR_COUNTRY_OF_ORIGIN,
#   VISITOR_HOME_AGGREGATION, BUCKETED_DWELL_TIMES

data <- dbGetQuery(con, sprintf("
  SELECT ID_STORE, NAICS_CODE, LOCATION_NAME, STREET_ADDRESS, CITY, POSTAL_CODE, ISO_COUNTRY_CODE, LONGITUDE, LATITUDE,
         DATE_RANGE_START, DATE_RANGE_END,
         VISITOR_COUNTS, MEDIAN_DWELL, DEVICE_TYPE, VISITS_BY_EACH_HOUR
  FROM read_parquet('%s/**/*.parquet')
  WHERE CAST(NAICS_CODE AS VARCHAR) = '722513'
    AND CAST(DATE_RANGE_END AS DATE) <= DATE '2018-12-31'",
                                veraset_path))

dbDisconnect(con, shutdown = TRUE)

# check what everything looks like ---------
#* Crosswalk ----------------------------
# check names
names(crosswalk)
head(crosswalk, 3)

# convert to datatable
setDT(crosswalk)

# overall summary
crosswalk[, .(
  observations = .N,
  unique_stores = uniqueN(ID_STORE),
  unique_placekeys = uniqueN(PLACEKEY),
  missing_stores = sum(is.na(ID_STORE)),
  missing_placekeys = sum(is.na(PLACEKEY))
)]

# duplicates
# more than one placekey per store
# 525351 stores with multiple placekeys?
crosswalk[, .N, by = ID_STORE][N > 1]

# these map to placekeys with like ~1 digit off?
crosswalk[ID_STORE %in% c(
  12683373, 12683403, 12683404
)]
 
# merging data -----------------------------------------------
# the way that we merge is going to be 
# safegraph -> crosswalk -> dewey
# make sure all are datatables
safegraph <- as.data.table(safegraph)

# merging safegraph and crosswalk and strip away everything that we dont need
crosswalk <- safegraph[crosswalk, .(LOCATION_NAME, ISO_COUNTRY_CODE, ID_STORE, PLACEKEY, NAICS_CODE, OPEN_HOURS), on = .(PLACEKEY)]
# checking coverage 
crosswalk[, .(
  observations = .N,
  unique_location = uniqueN(LOCATION_NAME ),
  missing_location = sum(is.na(LOCATION_NAME ))
)]

# stores with several placekeys keep the first one for now
crosswalk <- crosswalk[!is.na(PLACEKEY)]
crosswalk <- unique(crosswalk, by = "ID_STORE")
crosswalk[, match_method := "crosswalk"]

# now match on names and addresses ------------------------------
# check this is converted
data <- as.data.table(data)

# full list of restaurants
unique_restaurants <- unique(
  data[, .(ID_STORE,
           adv_name   = LOCATION_NAME,
           adv_street = STREET_ADDRESS,
           adv_zip    = POSTAL_CODE,
           lat        = LATITUDE,
           lon        = LONGITUDE)],
  by = "ID_STORE")

# pull out ones that there is no crosswalk to
unique_restaurants <- unique_restaurants[!ID_STORE %in% crosswalk$ID_STORE]
nrow(unique_restaurants) #check the number of rows on this 

# safegraph places we can match to
sg_places <- unique(
  safegraph[, .(
    PLACEKEY,
    LOCATION_NAME,
    ISO_COUNTRY_CODE,
    NAICS_CODE,
    OPEN_HOURS, OPENED_ON, CLOSED_ON,
    sg_street = STREET_ADDRESS,
    sg_zip = POSTAL_CODE
  )],
  by = "PLACEKEY"
)

# filter to just post 2018 places because now we are also matching on geography
sg_places[, `:=`(OPENED_ON = fifelse(OPENED_ON == "", NA, OPENED_ON),
                 CLOSED_ON = fifelse(CLOSED_ON == "", NA, CLOSED_ON))]
# post 2018
sg_2018 <- sg_places[(is.na(OPENED_ON) | OPENED_ON <= "2018-12") &
                       (is.na(CLOSED_ON) | CLOSED_ON >= "2018-01")]

# clean up addresses and names 
# swap leverything for abbreviation
swaps <- c(STREET = "ST", AVENUE = "AVE", BOULEVARD = "BLVD", ROAD = "RD",
           DRIVE = "DR", LANE = "LN", COURT = "CT", PARKWAY = "PKWY",
           HIGHWAY = "HWY", NORTH = "N", SOUTH = "S", EAST = "E", WEST = "W")

# run a function to make the swaps
clean_street <- function(x) {
  x <- toupper(x)
  x <- gsub("#.*", "", x) # drop "#12" and anything after
  x <- gsub("[^A-Z0-9 ]", " ", x) # drop punctuation
  x <- gsub("\\b(STE|SUITE|UNIT|APT)\\b.*", "", x) # drop unit
  for (long in names(swaps)) {
    x <- gsub(paste0("\\b", long, "\\b"), swaps[[long]], x)
  }
  x <- str_squish(x)
  x[x == ""] <- NA #squish it all together annd remove spacing
  x
}

# first word of the name only
# empty names become NA 
first_word <- function(x) {
  w <- word(toupper(gsub("[^A-Za-z0-9 ]", "", x)), 1)
  w[w == ""] <- NA
  w
}

# first 5 digits of the zip
# + pad to 5 digits so New England zips keep their leading zero
clean_zip <- function(x) {
  z <- substr(as.character(x), 1, 5)
  short <- !is.na(z) & nchar(z) < 5
  z[short] <- str_pad(z[short], 5, pad = "0")
  z
}

# apply to the restaurants 
unique_restaurants[,    `:=`(street_key = clean_street(adv_street),
                             zip5       = clean_zip(adv_zip),
                             name_word  = first_word(adv_name))]
unique_restaurants[, street_num := str_extract(street_key, "^[0-9]+")]

# apply to unique sg places skeleton
sg_places[, `:=`(street_key = clean_street(sg_street),
                 zip5       = clean_zip(sg_zip),
                 name_word  = first_word(LOCATION_NAME))]
sg_places[, street_num := str_extract(street_key, "^[0-9]+")]

# match on same street, same zip, first word of the name ------------
by_address <- merge(
  unique_restaurants[!is.na(street_key) & !is.na(zip5) & !is.na(name_word),
                     .(ID_STORE, street_key, zip5, name_word)],
  sg_places[!is.na(street_key) & !is.na(zip5) & !is.na(name_word),
            .(PLACEKEY, street_key, zip5, name_word)],
  by = c("street_key", "zip5", "name_word"),
  allow.cartesian = TRUE)   # NEW: several placekeys can share a street/zip/name

by_address <- unique(by_address, by = "ID_STORE")   # one match per store
by_address[, match_method := "address"]
nrow(by_address)

# fuzzy match -------------------------------
left <- unique_restaurants[!ID_STORE %in% by_address$ID_STORE]

by_fuzzy <- merge(
  left[!is.na(zip5) & !is.na(street_num) & !is.na(name_word),   # FIX: added name_word
       .(ID_STORE, zip5, street_num, street_key, name_word)],
  sg_places[!is.na(zip5) & !is.na(street_num) & !is.na(name_word),   # FIX: added name_word
            .(PLACEKEY, zip5, street_num,
              sg_street_key = street_key, sg_name_word = name_word)],
  by = c("zip5", "street_num"), allow.cartesian = TRUE
)

# edit distances
by_fuzzy[, street_dist := mapply(function(x, y) adist(x, y)[1], street_key, sg_street_key)]
by_fuzzy[, name_dist := mapply(function(x, y) adist(x, y)[1], name_word, sg_name_word)]

# keep close matches
by_fuzzy <- by_fuzzy[street_dist <= 5 & name_dist <= 3]

# keep closest candidate for each store
setorder(by_fuzzy, ID_STORE, street_dist, name_dist)
by_fuzzy <- unique(by_fuzzy, by = "ID_STORE")

# list the match method
by_fuzzy[, match_method := "fuzzy"]

# 6900 matched like this
nrow(by_fuzzy)

# geography match: matching similar stores that are within 100 M of a safagraph place -------------------------------  

#* clean restaurant data for geographic merging --------
# making a list of restaurants that are left and have lat long
still_left <- unique_restaurants[
  !ID_STORE %in% c(by_address$ID_STORE, by_fuzzy$ID_STORE) &
    !is.na(lat) & !is.na(lon)]

# drop coordinates shared by lots of stores
still_left[, n_at_coord := .N, by = .(lat, lon)]
still_left <- still_left[n_at_coord <= 10]

#* clean safegraph places that 
# drop missing from safegraph 
sg_geo <- sg_places[!is.na(sg_lat) & !is.na(sg_lon),
                    .(PLACEKEY, sg_name = LOCATION_NAME, sg_lat, sg_lon)]

# project to meters (EPSG:5070)
r_sf <- st_transform(st_as_sf(still_left, coords = c("lon", "lat"), crs = 4326), 5070)
s_sf <- st_transform(st_as_sf(sg_geo, coords = c("sg_lon", "sg_lat"), crs = 4326), 5070)

# find pairs that are within 100 m of each other
idx   <- st_is_within_distance(r_sf, s_sf, dist = 100)   # 100 m
pairs <- data.table(r = rep(seq_along(idx), lengths(idx)), s = unlist(idx))

# pull out the geographic coordinates
rc <- st_coordinates(r_sf)
sc <- st_coordinates(s_sf)

# now check if the store names of the two stores are similar enough and the distance is close enough
pairs[, `:=`(
  ID_STORE = r_sf$ID_STORE[r],
  PLACEKEY = s_sf$PLACEKEY[s],
  adv_key  = str_squish(gsub("[^A-Z0-9 ]", " ", toupper(r_sf$adv_name[r]))),
  sg_key   = str_squish(gsub("[^A-Z0-9 ]", " ", toupper(s_sf$sg_name[s]))),
  dist_m   = sqrt((rc[r, 1] - sc[s, 1])^2 + (rc[r, 2] - sc[s, 2])^2)
)]

pairs[, name_sim := stringsim(adv_key, sg_key, method = "jw")]  # Jaro winkler fuzzy match distance

# nearby and similar name, best candidate per store
by_geo <- pairs[name_sim >= 0.85] #this is the threshold for similarity 

# order the closest and pull out
setorder(by_geo, ID_STORE, -name_sim, dist_m)
by_geo <- unique(by_geo, by = "ID_STORE")
by_geo[, match_method := "geo"]
nrow(by_geo)

# extra component where we find people that are already 25 meters from each other
# then we can check these by hand
by_geo_only <- pairs[dist_m <= 25 & !ID_STORE %in% by_geo$ID_STORE]
by_geo_only[, n_cand := .N, by = ID_STORE]
by_geo_only <- by_geo_only[n_cand == 1]
by_geo_only[, match_method := "geo_only"]
nrow(by_geo_only)

# add the new matches to the crosswalk ---------------------------------
extra_matches <- by_address[, .(ID_STORE, PLACEKEY, match_method)]
extra_matches <- rbind(
  by_address[, .(ID_STORE, PLACEKEY, match_method)],
  by_fuzzy[,  .(ID_STORE, PLACEKEY, match_method)],
  by_geo[,    .(ID_STORE, PLACEKEY, match_method)],        # NEW
  by_geo_only[, .(ID_STORE, PLACEKEY, match_method)]       # NEW
)
# fix the columns so we can merge with the existing matches
extra_rows <- sg_places[extra_matches,
                        .(LOCATION_NAME, ISO_COUNTRY_CODE, ID_STORE, PLACEKEY,
                          NAICS_CODE, OPEN_HOURS, match_method),
                        on = .(PLACEKEY)]

# set the store IDs to numeric
crosswalk[,  ID_STORE := as.numeric(ID_STORE)]
extra_rows[, ID_STORE := as.numeric(ID_STORE)]
data[, ID_STORE := as.numeric(ID_STORE)]

# merge the crosswalk and extra rows
crosswalk <- rbind(crosswalk, extra_rows, fill = TRUE)

# attach the matches to the advan data ---------------------------------
match_lookup <- unique(crosswalk[, .(ID_STORE, PLACEKEY, match_method)],
                       by = "ID_STORE")

n_before <- nrow(data)
data <- merge(data, match_lookup, by = "ID_STORE", all.x = TRUE)
stopifnot(nrow(data) == n_before)

# check how the matching did ------------------------------
data[is.na(match_method), match_method := "unmatched"]

# by store
unique(data, by = "ID_STORE")[, .N, by = match_method][, pct := round(100 * N / sum(N), 1)][]

# run checks on the matching
check_matches <- extra_matches[sample(.N, min(.N, 25))]
check_matches <- unique_restaurants[check_matches, on = "ID_STORE"]
check_matches <- sg_places[check_matches, on = "PLACEKEY"]
check_matches[, .(ID_STORE, match_method, adv_name, LOCATION_NAME, adv_street, sg_street)]
head(data)

# dewey data cleaning ----------------------

#* clean geographic variables ---------------------------------
colnames(data)
dewey_restaurants <- dewey_restaurants %>%
  mutate(
    # poi_cbg is the census blokc, first 5 digits are fips
    county_fips = str_sub(poi_cbg, 1, 5),
    # first 2 are state fips
    state_fips = str_sub(poi_cbg, 1, 2)
  )

#* extract dwell-time buckets ---------------------------------
# bucketed_dwell_times variable buckets:
# <5 minutes
# 5-20 minutes
# 21-60 minutes
# 61-240 minutes
# >240 minutes

dewey_restaurants <- dewey_restaurants %>%
  mutate(
    # less than 5 minutes
    dwell_under_5 = as.numeric(
      str_extract(bucketed_dwell_times, "(?<=<5\":)\\d+")
    ),
    
    # 5-20 minutes
    dwell_5_20 = as.numeric(
      str_extract(bucketed_dwell_times, "(?<=5-20\":)\\d+")
    ),# open safegraph
    
    
    # 21-60 min
    dwell_21_60 = as.numeric(
      str_extract(bucketed_dwell_times, "(?<=21-60\":)\\d+")
    ),
    
    # 61-240 minutes
    dwell_61_240 = as.numeric(
      str_extract(bucketed_dwell_times, "(?<=61-240\":)\\d+")
    ),
    
    # 240 minutes
    dwell_over_240 = as.numeric(
      str_extract(bucketed_dwell_times, '(?<=">240":)\\d+')
    )
  )
#* load ICE data -----------------------------
# trac employment merged with nhgis data
trac_wages <- load("data/total_wages_restaurant.rds")

#* summary stats -----------------------------
dewey_restaurants <- dewey_restaurants %>%
  mutate(
    
    # total number of visits
    dwell_total =
      dwell_under_5 +
      dwell_5_20 +
      dwell_21_60 +
      dwell_61_240 +
      dwell_over_240,
    
    # Number of visits lasting more than 1 hour
    dwell_over_60 =
      dwell_61_240 +
      dwell_over_240,
    
    # Share of visits lasting more than 1 hour
    share_over_60 =
      dwell_over_60 / dwell_total,
    
    # Share of visits lasting more than 4 hours
    share_over_240 =
      dwell_over_240 / dwell_total
  )

#* save restaurant-level data ---------------------------------
#save(
 # dewey_restaurants,
 # file = "data/dewey_restaurants.rds"
#)

#* aggregate by county ----------------------------------------
dewey_county <- dewey_restaurants %>%
  group_by(county_fips) %>%
  summarise(
    # number of restaurants in the county
    restaurants = n(),
    
    # total visits in each dwell-time bucket
    dwell_under_5 = sum(dwell_under_5, na.rm = TRUE),
    dwell_5_20 = sum(dwell_5_20, na.rm = TRUE),
    dwell_21_60 = sum(dwell_21_60, na.rm = TRUE),
    dwell_61_240 = sum(dwell_61_240, na.rm = TRUE),
    dwell_over_240 = sum(dwell_over_240, na.rm = TRUE),
    
    # total visits
    dwell_total = sum(dwell_total, na.rm = TRUE),
    
    # total visits lasting more than hour
    dwell_over_60 = sum(dwell_over_60, na.rm = TRUE),
    .groups = "drop"
  )


#* county-level shares -------------------------------
dewey_county <- dewey_county %>%
  mutate(
    # share of visits lasting over hour
    share_over_60 =
      dwell_over_60 / dwell_total,
    
    # share of visits lasting more than four hours
    share_over_240 =
      dwell_over_240 / dwell_total
  )

#* do some more data quality checks 
dewey_restaurants %>%
  summarise(
    rows = n(),
    unique_stores = n_distinct(id_store),
    unique_placekeys = n_distinct(placekey),
    missing_store_id = sum(is.na(id_store)),
    missing_placekey = sum(is.na(placekey)),
    missing_cbg = sum(is.na(poi_cbg))
  )

#* dwell-time shares -------------------------------------------

dewey_restaurants <- dewey_restaurants %>%
  mutate(
    share_under_5 = if_else(
      dwell_total > 0, dwell_under_5 / dwell_total, NA_real_
    ),
    share_5_20 = if_else(
      dwell_total > 0, dwell_5_20 / dwell_total, NA_real_
    ),
    share_21_60 = if_else(
      dwell_total > 0, dwell_21_60 / dwell_total, NA_real_
    ),
    share_61_240 = if_else(
      dwell_total > 0, dwell_61_240 / dwell_total, NA_real_
    ),
    share_over_240 = if_else(
      dwell_total > 0, dwell_over_240 / dwell_total, NA_real_
    )
  )

# data quality checks -----------------------------------------

# missingness
dewey_restaurants %>%
  summarise(
    n_rows = n(),
    n_stores = n_distinct(id_store),
    n_placekeys = n_distinct(placekey),
    n_counties = n_distinct(county_fips),
    missing_dwell = sum(is.na(bucketed_dwell_times)),
    missing_location = sum(is.na(poi_cbg))
  )

# how the total visits are gonna be distributed
summary(dewey_restaurants$dwell_total)

# extreme values
quantile(
  dewey_restaurants$dwell_total,
  probs = c(0, .25, .5, .75, .9, .95, .99, 1),
  na.rm = TRUE
)

#* save county-level data -------------------------------------
# save(dewey_county, file = "data/dewey_county.Rdata")

# load patterns plus linking data -----------------------------
linking <- read.csv("data/patterns-plus-crosswalk-sample.csv",
                     stringsAsFactors = FALSE
)

# load dewey placekey data ------------------------------------
placekey <- read.csv("data/global-places-poi-geometry-sample.csv",
                  stringsAsFactors = FALSE
)

# filter to just US and food service
placekey <- placekey %>%
  filter(iso_country_code == "US") %>%
  filter(top_category == "Restaurants and Other Eating Places"
  )

# check duplicates
placekey %>%
  count(placekey) %>%
  filter(n > 1) %>%
  arrange(desc(n))

# merge all the data ------------------------------------------
# merge dewey and linking data on store_id
dewey_restaurants <- left_join(dewey_restaurants, linking, by = c("id_store" = "id_store"))

# merge dewey and placekey on placekey
dewey <- left_join(dewey, placekey, by = c("placekey" = "placekey"))

# check that this worked well # crosswalk diagnostics ---------------------------------------

# dewey records match the linking file
dewey_restaurants %>%
  summarise(
    total = n(),
    has_placekey = sum(!is.na(placekey)),
    unique_places = n_distinct(placekey, na.rm = TRUE)
  )

# merge with foia + trac data ---------------------------------


# visits by hour info:
