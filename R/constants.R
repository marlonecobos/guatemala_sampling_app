# Shared constants for the Guatemala Sampling Locality Manager app

REQUIRED_COLUMNS <- c(
  "Longitude", "Latitude",
  "bio_1", "bio_5", "bio_6", "bio_7",
  "bio_12", "bio_13", "bio_14", "bio_15",
  "PC1", "PC2", "Block", "site_id"
)

CHARACTER_COLUMNS <- c("site_id", "Block")
NUMERIC_COLUMNS <- setdiff(REQUIRED_COLUMNS, CHARACTER_COLUMNS)

ACCESSIBLE_DATA_PATH <- "data/accessible_points_subsampled.csv"
SELECTED_DATA_PATH <- "data/selected_sites_initial_id.csv"

COLOR_ACCESSIBLE_PLOT <- "gray70"
COLOR_ACCESSIBLE_MAP <- "#B3B3B3"
COLOR_PLANNED <- "#1B9E77"
COLOR_PRIORITY <- "#D95F02"
COLOR_UPLOADED <- "#7570B3"

DEFAULT_ACCESSIBLE_ALPHA <- 0.4
DEFAULT_N_PRIORITY <- 5L

GROUP_ACCESSIBLE <- "accessible"
GROUP_SELECTED <- "selected"
GROUP_HOVER <- "hover_highlight"
