# Data loading and validation helpers (base R only)

validate_site_data <- function(df, label = "dataset") {
  if (!is.data.frame(df)) {
    stop(sprintf("Expected a data.frame for %s.", label))
  }
  missing_cols <- setdiff(REQUIRED_COLUMNS, names(df))
  if (length(missing_cols) > 0L) {
    stop(
      sprintf(
        "Missing required column(s) in %s: %s",
        label,
        paste(missing_cols, collapse = ", ")
      )
    )
  }
  df <- df[, REQUIRED_COLUMNS, drop = FALSE]
  df$site_id <- as.character(df$site_id)
  rownames(df) <- NULL
  df
}

load_accessible_points <- function(path = ACCESSIBLE_DATA_PATH) {
  if (!file.exists(path)) {
    stop(sprintf("Accessible points file not found: %s", path))
  }
  df <- utils::read.csv(path, stringsAsFactors = FALSE)
  validate_site_data(df, label = "accessible points")
}

load_selected_sites <- function(path = SELECTED_DATA_PATH) {
  if (!file.exists(path)) {
    stop(sprintf("Selected sites file not found: %s", path))
  }
  df <- utils::read.csv(path, stringsAsFactors = FALSE)
  validate_site_data(df, label = "selected sites")
}

classify_selected_sites <- function(selected_df, n_priority = 0L) {
  n_rows <- nrow(selected_df)
  if (n_rows == 0L) {
    return(character(0))
  }
  n_prio <- max(0L, min(as.integer(n_priority), n_rows))
  status <- rep("Planned", n_rows)
  if (n_prio > 0L) {
    status[seq_len(n_prio)] <- "Priority/Sampled"
  }
  status
}
