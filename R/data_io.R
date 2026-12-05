# Data loading, validation, and table formatting helpers (base R only)

flatten_sheet_col <- function(x) {
  if (!is.list(x)) {
    return(x)
  }
  vapply(
    x,
    function(el) {
      if (is.null(el) || length(el) == 0L) {
        NA_character_
      } else {
        as.character(el[[1L]])
      }
    },
    character(1)
  )
}

validate_site_data <- function(df, label = "dataset") {
  if (!is.data.frame(df)) {
    stop(sprintf("Expected a data.frame for %s.", label))
  }
  df <- as.data.frame(df, stringsAsFactors = FALSE)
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

  for (col in CHARACTER_COLUMNS) {
    df[[col]] <- as.character(flatten_sheet_col(df[[col]]))
  }
  for (col in NUMERIC_COLUMNS) {
    df[[col]] <- suppressWarnings(as.numeric(flatten_sheet_col(df[[col]])))
  }

  rownames(df) <- NULL
  df
}

prepare_sites_for_save <- function(selected_df) {
  validate_site_data(selected_df, label = "selected sites")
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

clamp_n_priority <- function(n_priority, n_rows) {
  n_rows <- max(0L, as.integer(n_rows))
  if (is.null(n_priority) || length(n_priority) == 0L ||
      is.na(n_priority)) {
    return(0L)
  }
  max(0L, min(as.integer(n_priority), n_rows))
}

classify_selected_sites <- function(selected_df,
                                    n_priority = 0L,
                                    accessible_ids = NULL) {
  n_rows <- nrow(selected_df)
  if (n_rows == 0L) {
    return(character(0))
  }
  n_prio <- clamp_n_priority(n_priority, n_rows)
  status <- rep("Planned", n_rows)
  if (!is.null(accessible_ids)) {
    is_uploaded <- !(selected_df$site_id %in% accessible_ids)
    status[is_uploaded] <- "Uploaded"
  }
  if (n_prio > 0L) {
    status[seq_len(n_prio)] <- "Priority/Sampled"
  }
  status
}

build_selected_table <- function(selected_df,
                                 n_priority = 0L,
                                 accessible_ids = NULL) {
  n_rows <- nrow(selected_df)
  if (n_rows == 0L) {
    return(data.frame(
      Row = integer(0),
      site_id = character(0),
      Status = character(0),
      Block = character(0),
      Longitude = numeric(0),
      Latitude = numeric(0),
      PC1 = numeric(0),
      PC2 = numeric(0),
      stringsAsFactors = FALSE
    ))
  }
  status <- classify_selected_sites(
    selected_df,
    n_priority = n_priority,
    accessible_ids = accessible_ids
  )
  data.frame(
    Row = seq_len(n_rows),
    site_id = selected_df$site_id,
    Status = status,
    Block = as.character(selected_df$Block),
    Longitude = round(selected_df$Longitude, 4),
    Latitude = round(selected_df$Latitude, 4),
    PC1 = round(selected_df$PC1, 3),
    PC2 = round(selected_df$PC2, 3),
    stringsAsFactors = FALSE
  )
}
