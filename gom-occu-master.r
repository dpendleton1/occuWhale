
## FILL DETECTION COVARAIATE LIST OBJECTS AND 3D ARRAYS
#loop about season [i], then loop about survey [j], the loop about grid cell
for (i in 1:num_ssn){
  # isolate season
  tmpdat_sf_season <- tmpdat_sf |> filter(season == i)

  if (dim(tmpdat_sf_season)[1] == 0) {
    print(paste("season", i, "has no records. skipping to next season."))
    next
  }

  # find unique FILEIDs within the season[i]. each unique FILEID is a survey
  season_ufids <- unique(tmpdat_sf_season$FILEID)
  season_ufids
  num_season_ufids <- length(season_ufids)

  # initialize temporary spatial arrays needed for intersecting within the loop about surveys/ufids
  effort <- area_grid_sf
  jday <- area_grid_sf
  bft <- area_grid_sf

  # fill out columns to the maximum number of surveys
  # add two columns at the beginning to accommodate geometry and grid_id columns
  effort[, 3:(max_survs + 2)] <- NA
  jday[, 3:(max_survs + 2)] <- NA
  bft[, 3:(max_survs + 2)] <- NA

  #loop about individual surveys (FILEID) to obtain effort, jday, bft in each cell/polygon
  for (j in 1:num_season_ufids) {
    # filter tmpdat_sf_season for each fileid/survey. store as tmpdat_sf_season_survey
    # after this, 'tmpdat_sf_season_survey' has all records from season[i] and season_ufids[j] (season_ufids = survey)
    cmd <- paste("tmpdat_sf_season_survey = tmpdat_sf_season |> filter(FILEID == '", season_ufids[j], "')",
      sep = "")
    print(cmd)
    eval(parse(text = cmd))

    # intersect tmpdat_sf_season_survey with the grid, return tmpdat_sf_season_survey_grid
    # after this, 'tmpdat_sf_season_survey_grid' holds indices for each grid cell, within season[i] and survey[j]
    # the indices returned are used to compute mean/mode/etc of beaufort sea state within each cell
    tmpdat_sf_season_survey_grid <- st_intersects(
      area_grid_sf,
      tmpdat_sf_season_survey
    )

    # calculate effort using multilinestrings
    nereid_tracks <- tmpdat_sf_season_survey %>%
      group_by(on.effort.id) %>% # on/off effort
      arrange(FILEID, EVENTNO) %>% # put it in order
      filter(n() >= 2) %>% # drop groups with < 2 points
      summarise(do_union = FALSE) %>% #if you don't do this, it returns one row for each row of tmpdat_sf (your original thing)
      #st_geometry() %>% #this seems unnecessary
      st_cast("MULTILINESTRING")

    # create figures, if 'make_figs' flag is set to 'yes'
    if (make_figs == 'yes') {
      # if /figs does not exist, create it
      if (!file.exists(paste0(curr_dir, "/figs"))) {
        cmd <- paste0('mkdir ', curr_dir, "/figs")
        system(cmd)
      }

      sightings <- tmpdat_sf_season_survey |> filter(!is.na(SPECCODE))
      survey_map <- mapview(
        nereid_tracks,
        map.types = "OpenStreetMap",
        color = "red",
        lwd = 4,
        alpha = 1,
        popup = NULL
      ) +
        mapview(
          tmpdat_sf_season_survey,
          color = "blue",
          cex = 2,
          alpha = .2,
          popup = NULL
        ) +
        mapview(
          sightings,
          zcol = "SPECCODE",
          cex = 5, #sightings$NUMBER*5,
          layer.name = "Species" #,
          #popup = popupTable(sightings, zcol = c("SPECCODE", "NUMBER")
        ) +
        mapview(area_grid_sf)
      survey_map
      #write and view map as html file
      html_fl <- paste0(curr_dir, "/figs/", unique(tmpdat_sf_season$YEAR),
        "_ssn", i, "_surv", j, "_", season_ufids[j], ".html")
      mapshot(survey_map, url = html_fl) #save the map
    }

    # what the heck is this for?
    st_agr(area_grid_sf) <- "constant"
    st_agr(nereid_tracks) <- "constant"

    # intersect grid with survey trackline (multilinestring),
    # calculate and store trackline length in each grid cell
    intersection <- st_intersection(area_grid_sf, nereid_tracks) %>%
      #mutate(total_length = st_length(.)) %>%
      #mutate(total_length_km = as.numeric(total_length) * 0.001) %>% #changes length from [m] to <dbl> and converts from meters to kilometers
      #group_by(grid_id)
      mutate(total_length = st_length(.)) %>%
      mutate(total_length_km = as.numeric(total_length) * 0.001) %>%
      st_drop_geometry() %>%
      group_by(grid_id) %>%
      summarise(total_length_km = sum(total_length_km, na.rm = TRUE))
    # plot(intersection$polygon_sfc)

    # join the 'intersection' with grid_id. this creates a matrix with the same order as all the others (e.g. 'effort').
    effort_joined <- area_grid_sf %>%
      left_join(st_drop_geometry(intersection), by = "grid_id")

    # below, we add lengths from effort_joined into effort
    # store effort length from each grid cell into the column for survey j
    effort[, j + 2] <- effort_joined$total_length_km

    # fill jday array. 
    if (length(unique(tmpdat_sf_season_survey$date_jday_ET)) != 1) {
        print('>1 jday. STOP!')
        stop()
      } else {
      for (k in intersection$grid_id){ #loop only over cells that had effort
        jday[k, j + 2] <- as.numeric(unique(tmpdat_sf_season_survey$date_jday_ET))
     }
    }

    # fill bft array. 
    # beware that there may be cells that were surveyed but do not have bft values, 
    #   test it if you do not believe me. 
    #   the solution is to calculate a grand mean of all bft values on a survey,
    #   then fill missing values with the mean.
    #   as with jday above, we only loop through cells that had effort
    #
    # compute grand mean of bft values
    bft_vals = rep(NA_real_, length(intersection$grid_id)) #placeholder array with correct number of NAs
    for (k in 1:(length(intersection$grid_id))){ #loop over grid_id that have effort
      bft_vals[k] = mean(tmpdat_sf_season_survey$BEAUFORT[
      tmpdat_sf_season_survey_grid[[intersection$grid_id[k]]]], na.rm = TRUE) 
    }
    # calculate mean bft in cells that had effort. use this value to plug into cells with missing (NA, NAN) bft
    bft_grand_mean <- mean(bft_vals, na.rm = TRUE)
    
    # fill bft array, using grand mean where there were missing/NaN values in bft_vals (above)
    for (k in intersection$grid_id){ #loop only over cells that had effort
      if (is.nan(bft_vals[k])){
        bft[k, j+2] <- bft_grand_mean
      } else {
        bft[k, j+2] <- bft_vals[k]
      }
    }    
  }
    
  #name columns in 2D detection covariates
  names(effort)[3:(num_season_ufids + 2)] <- season_ufids
  names(jday)[3:(num_season_ufids + 2)] <- season_ufids
  names(bft)[3:(num_season_ufids + 2)] <- season_ufids

 # NA-out cells with no effort within jday, bft, other matricies
  # then get indices, then ask jday matrix (includes geom) to NA-out row/col elements where the non-geom effort matrix has NAs. That NA's out the correct spots in jday matrix.
  effort_drop = st_drop_geometry(effort) # remove geom from effort
  effort_drop_NA = which(is.na(effort_drop), arr.ind = T) # get row and column indices where effort matrix = NA
  effort_drop_NA[,2] = effort_drop_NA[,2]+1 # advance the column by one, to correct for the geom column present in matrices
  effort_drop_NA_list[[i]] = effort_drop_NA # insert into a list object. do not delete - needed in spp section
  #jday[effort_drop_NA_list[[i]]] = NA # use list element to NA-out elements of matrix
  #bft[effort_drop_NA_list[[i]]] = NA # use list element to NA-out elements of matrix
  #rm(effort_drop, effort_drop_NA) #do not delete effort_drop_NA_list[[]], as it is needed to NA-out cells in spp arrays below
  
  ## now we would like to know, for each site, how many repeat visits do we have within the season?
  repeatVisits = st_drop_geometry(effort) #drop geom
  repeatVisits = repeatVisits[,-1] #remove first column (grid_id)
  repeatVisits[is.na(repeatVisits)] = 0 #change NA to zero
  repeatVisits[repeatVisits>0] = 1 #change effort>0 to 1
  repeatVisits = rowSums(repeatVisits) #sum number of visits to each site
  #print(repeatVisits)
  reps[i,] = repeatVisits

  # fill 3d effort matrix
  cmd <- paste("effort3d[, , ",i,"] = as.matrix(st_drop_geometry(effort))", sep = "")
  #print(cmd)
  eval(parse(text = cmd))

  # fill 3d jday matrix
  cmd <- paste("jday3d[,,",i,"] = as.matrix(st_drop_geometry(jday))",sep = "")
  #print(cmd)
  eval(parse(text = cmd))

  # fill 3d bft matrix
  cmd <- paste("bft3d[,,", i, "] = as.matrix(st_drop_geometry(bft))", sep = "")
  #print(cmd)
  eval(parse(text = cmd))

  ### # optional: produce lists for each detection variable
  # # spatialize effort_list and jday_list, for uyear[i]
  effort_list[[i]] <- area_grid_sf
  jday_list[[i]] <- area_grid_sf
  bft_list[[i]] <- area_grid_sf

  effort_list[[i]] <- effort
  jday_list[[i]] <- jday
  bft_list[[i]] <- bft
  # ###

  # loop about species
  for (j in 1:num_spp) {
    print(spp[j])
    # generate one dataset holding only data for each species (no effort, etc)
    # the result will hold records for the species across all FILEIDs
    # example: HAPO = tmpdat_sf |> filter(SPECCODE == "HAPO")
    cmd <- paste(spp[j], "_season = tmpdat_sf_season |> filter(SPECCODE == '", spp[j], "')",
      sep = "")
    #print(cmd)
    eval(parse(text = cmd))

    # initialize sf object with grid cells for each species, by copying area_grid_sf
    # example: HAPO_grid_sf_ssn1 = area_grid_sf, note that it is season specific
    cmd <- paste(spp[j], "_ssn", i, "_grid_sf = area_grid_sf", sep = "")
    #print(cmd)
    eval(parse(text = cmd))

    # now make the same thing, but designated to hold NUMBER of animals in each sighting
    cmd <- paste(spp[j], "_N_ssn", i, "_grid_sf = area_grid_sf", sep = "")
    #print(cmd)
    eval(parse(text = cmd))

    # add columns to species grids so they have max_survs columns (plus columns for geom and grid_id)
    # example: HAPO_ssn1_grid_sf[,3:max_survs] = NA
    cmd <- paste(spp[j], "_ssn", i, "_grid_sf[,3:(max_survs+2)] = NA", sep = "")
    #print(cmd)
    eval(parse(text = cmd))

    # now do the same thing but for NUMBER of sightings
    cmd <- paste(spp[j], "_N_ssn", i, "_grid_sf[,3:(max_survs+2)] = NA", sep = "")
    #print(cmd)
    eval(parse(text = cmd))


    # loop about surveys and summarize species P/A & counts within cells
    for (k in 1:num_season_ufids) {
      print(season_ufids[k]) #display the fileid/survey

      # spp[j] for season[i] and survey[k]
      # example: HAPO_tmp = HAPO |> filter(FILEID == fids[j])
      cmd <- paste(spp[j], "_season_survey = ", spp[j], "_season |> filter(FILEID == '", season_ufids[k], "')",
        sep = "")
      #print(cmd)
      eval(parse(text = cmd))

      # within season[i] and survey[k], for spp[j], count number of SIGHTINGS (not number of ANIMALS) in each grid cell
      # example: HAPO_grid_sf$p116214 = lengths(st_intersects(area_grid_sf, HAPO_tmp))
      cmd = paste(spp[j], "_ssn", i, "_grid_sf[,k+2]", " = lengths(st_intersects(area_grid_sf,", spp[j], "_season_survey))", sep = "")
      #print(cmd)
      eval(parse(text = cmd))

      # within season[i] and survey[k], for spp[j], count number of ANIMALS (not number of SIGHTINGS) in each grid cell
      # use st_intersects to identify rows that have spp[j] within the polygon
      # 'idx' holds row numbers that have sightings within the cell/polygon
      # 'idx' is a sparse list with only one element, i.e. idx[[1]] = [2, 4, 1]
      cmd <- paste("idx = st_intersects(area_grid_sf,", spp[j], "_season_survey)", sep = "")
      #print(cmd)
      eval(parse(text = cmd))

      # Dynamically get the survey data frame for the current species (e.g., "RIWH_season_survey")
      survey_df <- get(paste0(spp[j], "_season_survey"))
      # Calculate the sum of NUMBER for each grid cell for this survey
      cell_sums <- sapply(idx, function(cell_indices) {
        if (length(cell_indices) == 0) {
          0
        } else {
          sum(survey_df$NUMBER[cell_indices], na.rm = TRUE)
        }
      })

      # Assign cell_sums into the grid sf object for survey k
      cmd <- paste(
        spp[j], "_N_ssn", i, "_grid_sf[, k + 2] <- cell_sums",
        sep = ""
      )
      #print(cmd)
      eval(parse(text = cmd))

      # # remove _season_survey created at the top of this loop
      # # this is not necessary as the new one writes over the old one
      # # there could be a case where it is needed
      # cmd <- paste("rm(", spp[j], "_season_survey)", sep = "")
      # print(cmd)
      # eval(parse(text = cmd))
    }

    # DO WE STILL NEED TO NA-OUT CELLS? NOW DETECTION COVARIATES ARE FIXED SO NAS ARE IN THE RIGHT SPOTS
    # NA-out grid cells that were not visited. If there is only one cell/polygon, this isn't necessary
    cmd <- paste(spp[j], "_ssn", i, "_grid_sf[effort_drop_NA_list[[", i, "]]] = NA", sep = "")
    #print(cmd)
    eval(parse(text = cmd))
    spp_ssn_name <- paste(spp[j], "_ssn", i, "_grid_sf", sep = "") #generate variable name for easy deleting later

    cmd <- paste(spp[j], "_N_ssn", i, "_grid_sf[effort_drop_NA_list[[", i, "]]] = NA", sep = "")
    #print(cmd)
    eval(parse(text = cmd))
    spp_ssn_name <- paste(spp[j], "_N_ssn", i, "_grid_sf", sep = "") #generate variable name for easy deleting later


    # add column names
    cmd <- paste("names(",
      spp[j], "_ssn", i, "_grid_sf)[3:(num_season_ufids+2)] = season_ufids",
      sep = "")
    #print(cmd)
    eval(parse(text = cmd))

    cmd <- paste("names(",
      spp[j], "_N_ssn", i, "_grid_sf)[3:(num_season_ufids+2)] = season_ufids",
      sep = "")
    #print(cmd)
    eval(parse(text = cmd))

    # fill 3d species matrix from the species list
    cmd <- paste(spp[j], "3d[,,", i, "] = as.matrix(st_drop_geometry(", spp[j], "_ssn", i, "_grid_sf))",
      sep = "")
    #print(cmd)
    eval(parse(text = cmd))

    # RIWH_N_3d does not yet exist, but maybe it should
    cmd <- paste(spp[j], "_N_3d[,,", i, "] = as.matrix(st_drop_geometry(", spp[j], "_N_ssn", i, "_grid_sf))",
      sep = "")
    #print(cmd)
    eval(parse(text = cmd))


    # # remove unnecessary matrices
    # cmd <- paste("rm(",
    #   #spp[j], ", ",
    #   #spp[j], "_season_survey",
    #   spp[j], 
    #   "_season", ")", sep = "")
    # print(cmd)
    # eval(parse(text = cmd))
  }

}
