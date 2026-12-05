# Site selection, locking, promotion, upload, and info helpers (base R)

generate_upload_ids <- function(n, existing_ids = character(0)) {
  if (n <= 0L) {
    return(character(0))
  }
  used <- as.character(existing_ids)
  out <- character(n)
  counter <- 1L
  found <- 0L
  while (found < n) {
    candidate <- sprintf("U_%03d", counter)
    if (!(candidate %in% used)) {
      found <- found + 1L
      out[found] <- candidate
      used <- c(used, candidate)
    }
    counter <- counter + 1L
  }
  out
}

append_uploaded_sites <- function(path, selected_df, accessible_df) {
  if (is.null(path) || !nzchar(path) || !file.exists(path)) {
    stop("Uploaded CSV file could not be read.")
  }
  df <- utils::read.csv(path, stringsAsFactors = FALSE)
  feature_cols <- setdiff(REQUIRED_COLUMNS, "site_id")
  missing_cols <- setdiff(feature_cols, names(df))
  if (length(missing_cols) > 0L) {
    stop(
      sprintf(
        "Uploaded CSV is missing required column(s): %s",
        paste(missing_cols, collapse = ", ")
      )
    )
  }

  n_input <- nrow(df)
  if (n_input == 0L) {
    return(list(
      data = selected_df,
      n_added = 0L,
      n_skipped = 0L
    ))
  }

  existing_ids <- unique(c(selected_df$site_id, accessible_df$site_id))
  if (!("site_id" %in% names(df))) {
    df$site_id <- generate_upload_ids(n_input, existing_ids)
  } else {
    df$site_id <- trimws(as.character(df$site_id))
    missing_id <- is.na(df$site_id) | !nzchar(df$site_id)
    if (any(missing_id)) {
      taken <- unique(c(existing_ids, df$site_id[!missing_id]))
      df$site_id[missing_id] <- generate_upload_ids(
        sum(missing_id),
        taken
      )
    }
  }

  df <- validate_site_data(df, label = "uploaded CSV")
  coord_cols <- c("Longitude", "Latitude", "PC1", "PC2")
  is_num <- vapply(df[, coord_cols, drop = FALSE], is.numeric, logical(1))
  if (!all(is_num) || anyNA(df[, coord_cols, drop = FALSE])) {
    stop("Columns Longitude, Latitude, PC1, and PC2 must be numeric.")
  }

  df <- df[!duplicated(df$site_id), , drop = FALSE]
  is_dup <- df$site_id %in% selected_df$site_id
  new_rows <- df[!is_dup, REQUIRED_COLUMNS, drop = FALSE]
  n_added <- nrow(new_rows)
  n_skipped <- n_input - n_added

  if (n_added == 0L) {
    return(list(
      data = selected_df,
      n_added = 0L,
      n_skipped = n_skipped
    ))
  }

  updated <- rbind(selected_df, new_rows)
  rownames(updated) <- NULL
  list(
    data = updated,
    n_added = n_added,
    n_skipped = n_skipped
  )
}

build_clickable_pool <- function(accessible_df, selected_df) {
  if (nrow(selected_df) == 0L) {
    return(accessible_df)
  }
  extra <- selected_df[
    !(selected_df$site_id %in% accessible_df$site_id),
    REQUIRED_COLUMNS,
    drop = FALSE
  ]
  if (nrow(extra) == 0L) {
    return(accessible_df)
  }
  combined <- rbind(extra, accessible_df)
  rownames(combined) <- NULL
  combined
}

toggle_site_selection <- function(selected_df,
                                  accessible_df,
                                  site_id,
                                  n_priority = 0L) {
  site_id <- as.character(site_id)
  n_prio <- clamp_n_priority(n_priority, nrow(selected_df))
  sel_idx <- match(site_id, selected_df$site_id)

  if (is.na(sel_idx)) {
    acc_idx <- match(site_id, accessible_df$site_id)
    if (is.na(acc_idx)) {
      return(list(
        data = selected_df,
        action = "not_found",
        site_id = site_id,
        row_index = NA_integer_
      ))
    }
    new_row <- accessible_df[acc_idx, REQUIRED_COLUMNS, drop = FALSE]
    updated <- rbind(selected_df, new_row)
    rownames(updated) <- NULL
    return(list(
      data = updated,
      action = "added",
      site_id = site_id,
      row_index = nrow(updated)
    ))
  }

  if (sel_idx <= n_prio) {
    return(list(
      data = selected_df,
      action = "locked",
      site_id = site_id,
      row_index = sel_idx
    ))
  }

  updated <- selected_df[-sel_idx, , drop = FALSE]
  rownames(updated) <- NULL
  list(
    data = updated,
    action = "removed",
    site_id = site_id,
    row_index = sel_idx
  )
}

get_planned_site_ids <- function(selected_df, n_priority = 0L) {
  n_rows <- nrow(selected_df)
  n_prio <- clamp_n_priority(n_priority, n_rows)
  if (n_rows == 0L || n_prio >= n_rows) {
    return(character(0))
  }
  selected_df$site_id[seq.int(n_prio + 1L, n_rows)]
}

promote_site_to_priority <- function(selected_df, site_id, n_priority = 0L) {
  n_rows <- nrow(selected_df)
  n_prio <- clamp_n_priority(n_priority, n_rows)
  if (is.null(site_id) || length(site_id) == 0L || !nzchar(site_id)) {
    return(list(
      data = selected_df,
      n_priority = n_prio,
      promoted = FALSE,
      site_id = NA_character_
    ))
  }

  site_id <- as.character(site_id)
  idx <- match(site_id, selected_df$site_id)
  if (is.na(idx) || idx <= n_prio) {
    return(list(
      data = selected_df,
      n_priority = n_prio,
      promoted = FALSE,
      site_id = site_id
    ))
  }

  target_pos <- n_prio + 1L
  updated <- selected_df
  if (idx > target_pos) {
    prefix <- if (n_prio > 0L) seq_len(n_prio) else integer(0)
    middle <- seq.int(target_pos, idx - 1L)
    suffix <- if (idx < n_rows) seq.int(idx + 1L, n_rows) else integer(0)
    updated <- selected_df[c(prefix, idx, middle, suffix), , drop = FALSE]
    rownames(updated) <- NULL
  }

  list(
    data = updated,
    n_priority = target_pos,
    promoted = TRUE,
    site_id = site_id
  )
}

format_point_info <- function(point_row) {
  if (is.null(point_row) || !is.data.frame(point_row) ||
      nrow(point_row) == 0L) {
    return(
      "Hover over or click a point in the PC plot to inspect its details."
    )
  }
  row <- point_row[1L, , drop = FALSE]
  sprintf(
    paste0(
      "site_id: %s | Block: %s | Longitude: %.4f | Latitude: %.4f | ",
      "bio_1: %.2f | bio_12: %.0f"
    ),
    row$site_id,
    row$Block,
    row$Longitude,
    row$Latitude,
    row$bio_1,
    row$bio_12
  )
}
