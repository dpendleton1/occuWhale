rm(list = ls())

## LOAD LIBRARIES
library(tidyverse)
library(sf)
library(dplyr)
library(webshot) #needed to save maps. on new systems, may have to do: webshot::install_phantomjs()
library(mapview) #needed to make maps
library(tmap)
library(googledrive)

#find current directory, setwd to current directory
curr_dir <- dirname(rstudioapi::getSourceEditorContext()$path)
setwd(curr_dir)

## inputs
#years
begYEAR <- 1987
endYEAR <- 1995
#months
begMONTH <- 8
endMONTH <- 9

#August only for testing purposes
#ssn_beg=rbind(c(8,1))
#ssn_end=rbind(c(8,31))

#August and September
ssn_beg=rbind(c(8,1), c(9,1))
ssn_end=rbind(c(8,31), c(9,30))

#entire season August through September
#ssn_beg=rbind(c(8,1))
#ssn_end=rbind(c(9,30))

#entire season July through October
#ssn_beg=rbind(c(7,1))
#ssn_end=rbind(c(10,31))

#season monthly August and September
# ssn_beg=rbind(c(7,1), c(8,1), c(9,1), c(10,1))
# ssn_end=rbind(c(7,31),c(8,31), c(9,30), c(10,31))

#season bi-monthly July - October
# ssn_beg=rbind(c(7,1), c(7,16), c(8,1), c(8,16), c(9,1), c(9,16), c(10,1), c(10,16))
# ssn_end=rbind(c(7,15), c(7,31), c(8,15), c(8,30), c(9,15), c(9,30), c(10,15), c(10,31))

#season bi-monthly August - September
#ssn_beg <- rbind(c(8, 1), c(8, 16), c(9, 1), c(9, 16))
#ssn_end <- rbind(c(8, 15), c(8, 30), c(9, 15), c(9, 30))

# season two-week July - October
# ssn_beg = rbind(c(7,1), c(7,15), c(7,29), c(8,12), c(8,26), c(9,9), c(9,23), c(10,7), c(10,21))
# ssn_end = rbind(c(7,14), c(7,28), c(8,11), c(8,25), c(9,8), c(9,22), c(10,6), c(10,20), c(10,31))

# if necessary, download the data
#file_loc = "~/Documents/WorkDocuments/Projects/Fundy/Dan & Kelsey All FUNDY data 05-19-2023.CSV"
file_loc <- paste0(
  curr_dir,
  "/data/",
  "Copy of Dan & Kelsey All FUNDY data 05-19-2023.CSV"
)
if (!file.exists(file_loc)) {
  #if file already exists, this statement will not be

  is_googledrive_available <- require("googledrive") #logial variable indicating if the package is installed

  # install googledrive if necessary
  if (is_googledrive_available == FALSE) {
    install.packages("googledrive")
  }

  #download the file
  library("googledrive")
  setwd(paste0(curr_dir, "/data/"))
  drive_download("Copy of Dan & Kelsey All FUNDY data 05-19-2023.CSV")
  setwd(curr_dir)
}

## import data
dat <- read_csv(
  file = file_loc,
  col_types = cols(
    FILEID = col_character(),
    EVENTNO = col_double(),
    MONTH = col_double(),
    DAY = col_double(),
    YEAR = col_double(),
    GMT = col_double(),
    LATITUDE = col_double(),
    LONGITUDE = col_double(),
    LEGTYPE = col_double(),
    LEGSTAGE = col_double(),
    ALT = col_double(),
    HEADING = col_double(),
    WX = col_character(),
    CLOUD = col_double(),
    VISIBLTY = col_double(),
    BEAUFORT = col_double(),
    SPECCODE = col_character(),
    IDREL = col_double(),
    NUMBER = col_double(),
    CONFIDNC = col_double()
  )
)

#restrict to R/V Nereid
dat <- dat %>%
  filter(PLATFORM == 99)

# discard opportunistic surveys
dat <- dat %>%
  mutate(fileid = str_sub(FILEID, start = 1, end = 1)) %>%
  filter(fileid == "P" | fileid == "p") %>%
  dplyr::select(-fileid)

dat$date_ymd_gmt <- as.Date(
  with(dat, paste(YEAR, MONTH, DAY, sep = "-")),
  "%Y-%m-%d"
)
source('padstr0.R')
GMT_strings <- padstr0(dat$GMT, 6) #pad GMT times so they have 6 digits
#correct instances where "200000" was stored as "02e+05"
GMT_strings[which(GMT_strings == "02e+05")] <- "200000"
GMT_strings <- paste(dat$date_ymd_gmt, GMT_strings) #append ymd to hms
dat$datetime_GMT <- ymd_hms(GMT_strings, tz = 'GMT') #convert
dat$datetime_ET <- with_tz(dat$datetime_GMT, "US/Eastern")
dat$date_jday_ET <- format(dat$datetime_ET, "%j") #calculate jday based on US/Eastern time
rm(GMT_strings)

#create Year Month Day columns based on US/Eastern tz
dat$YEAR_ET <- as.numeric(format(dat$datetime_ET, "%Y"))
dat$MONTH_ET <- as.numeric(format(dat$datetime_ET, "%m"))
dat$DAY_ET <- as.numeric(format(dat$datetime_ET, "%d"))

# keep only desired years and months (based on US/Eastern tz)
dat <- dat %>%
  filter(YEAR_ET >= begYEAR & YEAR_ET <= endYEAR)
dat <- dat %>%
  filter(MONTH_ET >= begMONTH & MONTH_ET <= endMONTH)

# create seasons matrix
source('makeSeasons.R')
season <- makeSeasons(begYEAR, endYEAR, ssn_beg, ssn_end)
ssn_beg_date <- as.Date(
  paste(season[, 1], season[, 2], season[, 3], sep = "-"),
  "%Y-%m-%d"
)
ssn_end_date <- as.Date(
  paste(season[, 1], season[, 4], season[, 5], sep = "-"),
  "%Y-%m-%d"
)
ssn_no <- season$SSN_NO
num_ssn <- max(ssn_no)
ssn_no_grpd <- season$SSN_GRPD_NO
# insert columns with season and season_grpd
dat$season <- NA
dat$season_grpd <- NA
for (i in 1:length(ssn_beg_date)) {
  I <- which(
    dat$datetime_ET >= ssn_beg_date[i] & dat$datetime_ET <= ssn_end_date[i]
  )
  dat$season[I] <- ssn_no[i]
  dat$season_grpd[I] <- ssn_no_grpd[i]
}
dat <- dat %>%
  mutate(
    on.off.eff = if_else(
      (
        BEAUFORT <= 6 & # normally require sea state 0-3, but sea state will be covariate on detection in this model
          (
            (LEGTYPE == 5 & (LEGSTAGE == 1 | LEGSTAGE == 2 | LEGSTAGE == 5)) | #start, continue, end watch while ship not underway
              (LEGTYPE == 6 & (LEGSTAGE == 1 | LEGSTAGE == 2 | LEGSTAGE == 5)) #legtype = 6 indicates ship not underway (listening station)
          ) &
          (VISIBLTY >= 2 | VISIBLTY == -1) & #pre-2020 changes to NARWC Sightings Database, VISIBLTY >=2 or -1 indicates visibility of at least 2 nautical miles. Negative numbers are no longer used, however this dataset was obtained in 2019 before the change.
          (IDREL == 3 | is.na(IDREL)) # if there is a sighting, IDREL must = 3. If no sightings, then IDREL should be NA
      ),
      1,
      0
    )
  ) %>%
  #now replace all NA with 0 because those are off-effort
  mutate(on.off.eff = ifelse(is.na(on.off.eff), 0, on.off.eff))

# create unique identifier for continuous segments of on-effort
# use cumsum(abs(diff())) to create continuous numbers based upon on.off.eff
dat <- dat %>%
  mutate(on.effort.id = c(1, cumsum(abs(diff(dat$on.off.eff))) + 1))
# filter out on.off.eff == 0
dat <- dat %>%
  filter(dat$on.off.eff != 0)

## REDUCE SIZE OF THE DATASET
keep.cols <- c(
  "FILEID",
  "EVENTNO",
  "YEAR",
  "MONTH",
  "DAY",
  "BEAUFORT",
  "LEGTYPE",
  "LEGSTAGE",
  "LATITUDE",
  "LONGITUDE",
  "SPECCODE",
  "IDREL",
  "NUMBER",
  "datetime_ET",
  "date_jday_ET",
  "on.off.eff",
  "season",
  "season_grpd",
  "on.effort.id"
)
tmpdat <- dat %>%
  dplyr::select(all_of(keep.cols)) #%>%
rm(keep.cols)

#write.csv(dat, file = "dat_with_dist.csv")
#write.csv(tmpdat, file = "tmpdat.csv")

#make_figs = 'no'
make_figs <- 'yes'

## ADD GEOMETRY TO DATASET AND MAKE INTO SF OBJECT
#matrix of lat and long
locs <- cbind(tmpdat$LONGITUDE, tmpdat$LATITUDE) #raw long/lat points
#convert locations to sfg object of points or linestrings
locs_pts <- sfheaders::sf_point(obj = locs) #sfg object (actually it says it's a 'sf' object)

# #convert to sfc object
locs_sfc <- st_as_sfc(locs_pts, crs = "EPSG:4326") #sfc object, but CRS doesn't stick. should work though.
st_crs(locs_sfc) <- "EPSG:4326" #this sets CRS and it sticks

#convert data to sf object, appending original dataset
tmpdat_sf <- st_sf(tmpdat, geometry = locs_sfc) # sf object
rm(locs, locs_pts, locs_sfc) # clean up environment

## CREATE A GRID WITH SPATIAL INFORMATION AND GRID_IDS
cell_size = 0.05
area_grid = st_make_grid(tmpdat_sf, c(cell_size, cell_size), what = "polygons", square = FALSE)
mapview(area_grid, map.types = "OpenStreetMap")

# define study area as a polygon
#bof polygon from a file that i had on my computer
polygon_matrix = cbind(
  lon = c(-66.45, -66.28, -66.28, -66.37, -66.50, -66.62, -66.62, -66.45),
  lat = c(44.82, 44.78, 44.67, 44.55, 44.48, 44.48, 44.70, 44.82)
)
polygon_sfc = st_sfc(st_polygon(list(polygon_matrix))) #create sfc object
st_crs(polygon_sfc) = "EPSG:4326" #insert crs
in_pts <- st_intersects(area_grid, polygon_sfc, sparse = FALSE) #find cells inside of polygon
area_grid <- area_grid[in_pts] #reduce to list of cells only inside of polygon
mapview(area_grid, map.types = "OpenStreetMap")
rm(in_pts, polygon_sfc, polygon_matrix)

## remove surveys that did not go into the grid defined above
# create one polygon from grid cells. this simplifies evaluation of whether or not there was effort in any of the grid cells
union_area_grid <- st_union(area_grid)

# create vessel tracks for each FILEID
tracks <- tmpdat_sf %>%
  group_by(FILEID, on.effort.id) %>%
  arrange(FILEID, EVENTNO) %>% # put it in order
  filter(n() >= 2) %>% # drop groups with < 2 points
  summarise(do_union = FALSE) %>% #if you don't do this, it returns one row for each row of tmpdat_sf (your original thing)
  #st_geometry() #%>%
  st_cast("MULTILINESTRING")

# determine which FILEID tracks intersect the polygon
#   create logical array identifying FILEIDs that do/don't have effort within the unionized polygon
#   specify 'sparse = FALSE' to return a logical array
tracks$intersection <- st_intersects(union_area_grid, tracks, sparse = FALSE)[1, ]

# list of FILEIDs that intersect the unionized polygon
IN_fileids <- tracks$FILEID[tracks$intersection]

# discard FILEIDs that do not intersect the polygon
tmpdat_sf <- tmpdat_sf %>%
  filter(FILEID %in% IN_fileids)

#rm(tracks, IN_fileids)

# To sf and add grid ID
#area_grid_sf = vector("list", num_fids) #DELETE??
area_grid_sf = st_sf(area_grid)
mapview(area_grid_sf, map.types = "OpenStreetMap") #map cells before adding grid_id
area_grid_sf = area_grid_sf %>% # add grid ID
  mutate(grid_id = 1:length(lengths(area_grid)))

#number of cells in the grid
num_cells = dim(area_grid_sf)[1]
print(num_cells)
rm(area_grid)

# now that you have the grid set up, you should be able to create a new column in
# tmpdat_sf for grid_id and label all the rows for each grid cell this may help
# in error checking later
tmpdat_sf$grid_id <- NA
grid_id_list <- st_intersects(area_grid_sf, tmpdat_sf) #[i THINK] these are all row numbers from the dataset that are within the grid cells
for (ii in 1:num_cells) {
  #for each grid cell, insert the number of the grid cell in the correct row of tmpdat_ssf_season_survey
  tmpdat_sf$grid_id[grid_id_list[[ii]]] <- ii
}
rm(ii)

## count number of surveys in each season. use maximum as number of columns in final occupancy matrix
num_survs = tibble(
  ssn = ssn_no,
  num = NA)
for (i in 1:num_ssn){
  tmpdat_sf_ssn = tmpdat_sf |> filter(season == ssn_no[i])
  num_survs[i,2] = length(unique(tmpdat_sf_ssn$FILEID))
}
rm(tmpdat_sf_ssn, i)
max_survs = max(num_survs[,2])
print(num_survs)
print(max_survs)

## CREATE DETECTION COVARIATE LISTS
# need to produce one effort grid for each season. here we construct lists to store these values.
# each season will be one element of effort_list, jday_list, and so on
effort_drop_NA_list <- vector("list", num_ssn) #list to hold positions of NA (needed for NA-ing out values in other matrices). No required if there is only once cell/polygon
effort_list <- vector("list", num_ssn) #holds effort for each survey and cell, computed using linestrings
jday_list <- vector("list", num_ssn) #holds jday for each survey and cell
bft_list <- vector("list", num_ssn) #holds beafort sea state for each survey and cell

## CREATE ARRAYS TO HOLD SPECIES DETECTION HISTORIES & DETECTION COVARIATE ARRAYS FOR JAGS MODELLING
# enumerate species and count them
spp <- unique(dat$SPECCODE[!is.na(dat$SPECCODE)]) #need array for each species in each year (primary period)
spp <- "RIWH" #reduce to RIWH for simplicity
num_spp <- length(spp)
print(num_spp)

# this 'spp3d' will be a template to be copied and values stored in it for each species.
# values of these matrices will be populated later
spp3d <- array(dim = c(num_cells, max_survs + 1, num_ssn)) #create this and copy/rename for species in this loop, and copy to detection covariates below this loop

# loop about species to create matrices for use in jags code
for (j in 1:num_spp) {
  print(spp[j])
  # generate 3d array to hold detections / non-detections. initialize 3d array
  # array for P/A
  cmd <- paste(spp[j], "3d = spp3d", sep = "")
  eval(parse(text = cmd))
  # array for NUMBER/counts
  cmd <- paste(spp[j], "_N_3d = spp3d", sep = "")
  eval(parse(text = cmd))

}

# 3d matrices for effort and jday, and any other detection covariates
effort3d <- spp3d #effort from linestrings
jday3d <- spp3d
bft3d <- spp3d

# reps (repeats) array to store repeat visits to each cell in order to determine if we need to adjust the size of cells or the time frame of seasons
reps = matrix(data = NA, nrow = num_ssn, ncol = num_cells) #store number visits to each cell
