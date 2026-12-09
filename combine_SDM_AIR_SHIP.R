library(dplyr)
library(readr)

data_dir <- "/Users/dan/Documents/GitHub/occuWhale/data/ORCCdata"
sdm_files <- list.files(data_dir, pattern = "^SDM.*\\.CSV$", full.names = TRUE, ignore.case = TRUE)

# 1. Read all files with all columns as character type to avoid type conflicts
sdm_df <- bind_rows(lapply(sdm_files, function(f) {
  read_csv(f, col_types = cols(.default = col_character()), show_col_types = FALSE)
}))

# 2. Convert HEADING (and any other desired columns) to numeric, turning characters into NA
sdm_df <- sdm_df %>%
  mutate(
    HEADING = suppressWarnings(as.numeric(HEADING)),
    ALT     = suppressWarnings(as.numeric(ALT))
  )

# Save the data frame
saveRDS(sdm_df, file = "sdm_df.rds")

# Load the data frame back into R
# sdm_df <- readRDS("sdm_df.rds")