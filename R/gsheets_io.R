# Google Sheets authentication, startup read, and save helpers

load_gsheets_env <- function() {
  sheet_id <- trimws(Sys.getenv("GSHEETS_SHEET_ID", unset = ""))
  if (!nzchar(sheet_id) && file.exists(".Renviron")) {
    readRenviron(".Renviron")
    sheet_id <- trimws(Sys.getenv("GSHEETS_SHEET_ID", unset = ""))
  }
  list(
    sheet_id = sheet_id,
    key_path = trimws(Sys.getenv("GSHEETS_KEY_PATH", unset = "")),
    json_content = Sys.getenv("GSHEETS_JSON_CONTENT", unset = "")
  )
}

write_json_to_temp <- function(json_content) {
  tmp_file <- tempfile(pattern = "gs4_key_", fileext = ".json")
  cat(json_content, file = tmp_file)
  Sys.chmod(tmp_file, mode = "0600")
  tmp_file
}

auth_gsheets <- function(env_cfg) {
  if (nzchar(trimws(env_cfg$json_content))) {
    auth_path <- write_json_to_temp(env_cfg$json_content)
    googlesheets4::gs4_auth(path = auth_path)
    return(list(ok = TRUE, method = "json_env", message = NULL))
  }

  if (nzchar(env_cfg$key_path)) {
    if (!file.exists(env_cfg$key_path)) {
      return(list(
        ok = FALSE,
        method = "none",
        message = sprintf(
          "GSHEETS_KEY_PATH file not found (%s); using local CSV.",
          env_cfg$key_path
        )
      ))
    }
    googlesheets4::gs4_auth(path = env_cfg$key_path)
    return(list(ok = TRUE, method = "key_file", message = NULL))
  }

  list(
    ok = FALSE,
    method = "none",
    message = paste(
      "Google Sheets credentials not configured;",
      "loaded local fallback CSV."
    )
  )
}

read_sites_from_gsheets <- function(sheet_id) {
  raw_df <- googlesheets4::read_sheet(ss = sheet_id, sheet = 1)
  validate_site_data(raw_df, label = "Google Sheet")
}

init_gsheets_and_load <- function(fallback_path = SELECTED_DATA_PATH) {
  env_cfg <- load_gsheets_env()

  if (!nzchar(env_cfg$sheet_id)) {
    return(list(
      data = load_selected_sites(fallback_path),
      source = "local",
      connected = FALSE,
      sheet_id = "",
      warning = paste(
        "GSHEETS_SHEET_ID not set; loaded local fallback CSV."
      )
    ))
  }

  auth_res <- tryCatch(
    auth_gsheets(env_cfg),
    error = function(e) {
      list(
        ok = FALSE,
        method = "none",
        message = sprintf(
          "Google Sheets auth failed (%s); loaded local fallback CSV.",
          conditionMessage(e)
        )
      )
    }
  )

  if (!isTRUE(auth_res$ok)) {
    return(list(
      data = load_selected_sites(fallback_path),
      source = "local",
      connected = FALSE,
      sheet_id = env_cfg$sheet_id,
      warning = auth_res$message
    ))
  }

  sheet_data <- tryCatch(
    read_sites_from_gsheets(env_cfg$sheet_id),
    error = function(e) {
      structure(
        list(message = conditionMessage(e)),
        class = "gsheets_read_error"
      )
    }
  )

  if (inherits(sheet_data, "gsheets_read_error")) {
    return(list(
      data = load_selected_sites(fallback_path),
      source = "local",
      connected = TRUE,
      sheet_id = env_cfg$sheet_id,
      warning = sprintf(
        "Failed to read Google Sheet (%s); loaded local fallback CSV.",
        sheet_data$message
      )
    ))
  }

  list(
    data = sheet_data,
    source = "gsheets",
    connected = TRUE,
    sheet_id = env_cfg$sheet_id,
    warning = NULL
  )
}

save_sites_to_gsheets <- function(selected_df, sheet_id) {
  if (is.null(sheet_id) || !nzchar(sheet_id)) {
    stop("GSHEETS_SHEET_ID is not configured.")
  }
  clean_df <- prepare_sites_for_save(selected_df)
  googlesheets4::sheet_write(data = clean_df, ss = sheet_id, sheet = 1)
  nrow(clean_df)
}
