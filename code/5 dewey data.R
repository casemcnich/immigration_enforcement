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
# light columns only. The big text columns are what usually run you out of memory.
# To add one back, copy its name into the SELECT list:
#   VISITS_BY_DAY, VISITS_BY_EACH_HOUR, VISITOR_COUNTRY_OF_ORIGIN,
#   VISITOR_HOME_AGGREGATION, BUCKETED_DWELL_TIMES
data <- dbGetQuery(con, sprintf("
  SELECT ID_STORE, NAICS_CODE, POSTAL_CODE,
         DATE_RANGE_START, DATE_RANGE_END,
         VISIT_COUNTS, VISITOR_COUNTS, MEDIAN_DWELL, DEVICE_TYPE, VISITS_BY_EACH_HOUR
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

# note on this: Also note that a placekey can occasionally map to multiple store IDs
# due to POI restatements, so de-duplicate as needed.
# Spend covers US POIs only, so non-US locations won't match.
# more than one store per placekey
crosswalk[, .N, by = PLACEKEY][N > 1]
# duplicate rows
crosswalk[duplicated(crosswalk)]

#* Safegraph  ----------------------------
# check names
names(safegraph)
head(safegraph, 3)

# convert to datatable
setDT(safegraph)

# overall summary
safegraph[, .(
  observations = .N,
  unique_stores = uniqueN(STORE_ID),
  unique_placekeys = uniqueN(PLACEKEY),
  missing_stores = sum(is.na(STORE_ID)),
  missing_placekeys = sum(is.na(PLACEKEY))
)]

# duplicates
# there are likewise 22078 duplcate store IDs in this data
# more than one placekey per store
safegraph[, .N, by = STORE_ID][N > 1]
# check on these too
safegraph[STORE_ID %in% c(
  18701, 70004, 45537
)]
# these ones are very different ??

# more than one store per placekey
safegraph[, .N, by = PLACEKEY][N > 1]
# duplicate rows
safegraph[duplicated(safegraph)]

#* advan  ----------------------------
# convert to datatable
setDT(data)
# check names
names(data)
head(data, 3)

# overall summary
data[, .(
  observations = .N,
  unique_stores = uniqueN(ID_STORE ),
  missing_stores = sum(is.na(ID_STORE ))
)]

# this kinda makes sense because there should be repeated observations
# duplicates
data[, .N, by = ID_STORE][N > 1]

# change class to double 
data[, ID_STORE := as.numeric(ID_STORE)]

# duplicate rows
# data[duplicated(data)]

# merging data -----------------------------------------------
# the way that we merge is going to be 
# safegraph -> crosswalk -> dewey

# merging safegraph and crosswalk and strip away everything that we dont need
crosswalk <- safegraph[crosswalk, .(LOCATION_NAME, ISO_COUNTRY_CODE, ID_STORE, PLACEKEY, NAICS_CODE, OPEN_HOURS), on = .(PLACEKEY)]
# checking coverage 
crosswalk[, .(
  observations = .N,
  unique_location = uniqueN(LOCATION_NAME ),
  missing_location = sum(is.na(LOCATION_NAME ))
)]

# merge with dewey data
data <- crosswalk[data, on = .(ID_STORE = ID_STORE)]

# checking coverage as well
data[, .(
  observations = .N,
  unique_location = uniqueN(LOCATION_NAME ),
  missing_location = sum(is.na(LOCATION_NAME ))
)]


# dewey data cleaning ----------------------
# trim the dewey names
names(data) <- names(data) %>%
  str_trim()

#* clean geographic variables ---------------------------------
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
lazy_safegraph <- open_dataset(safegraph_path, format = "parquet")
safegraph <- collect(lazy_safegraph)
    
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



