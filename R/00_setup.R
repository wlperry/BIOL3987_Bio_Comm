# 00_setup.R
# Shared settings and helper functions for the BIOL 3987 Canvas scripts.
# Every other script starts with: source(here::here("R", "00_setup.R"))
#
# Needs CANVAS_API_KEY and CANVAS_BASE_URL in ~/.Renviron
# (usethis::edit_r_environ(), then restart R).

library(tidyverse)
library(httr2)
library(lubridate)
library(here)

# Course settings --------------------------------------------------------
course_id   <- 506222              # canvas.umn.edu/courses/506222
talks_root  <- "Student_Talks"     # top folder in Canvas Files
class_tz    <- "America/Chicago"
class_start <- "10:00"
class_end   <- "10:50"
room        <- "[Building and room]"
announce_time <- "09:00"           # announcements go out the day before

# Name of the assignment where students submit (and update) their talk
# title. 03_talk_titles.R creates it if it doesn't exist yet.
title_assignment_name <- "Talk title"

# Assignment IDs, from each assignment's URL:
#   canvas.umn.edu/courses/506222/assignments/7654321 -> 7654321
# Fill these in once the three assignments exist in Canvas.
assignment_ids <- c(
  abstract = 1111111,
  poster   = 2222222,
  slides   = 3333333
)

# Local paths. data/, student_talks/ and output/ are git-ignored because
# they hold student names and student work. Never commit them.
schedule_file     <- here("data", "talk_schedule.csv")
student_talks_dir <- here("student_talks")
output_dir        <- here("output")

# TRUE = change nothing in Canvas, just report. Scripts can override.
dry_run <- TRUE

base_url <- Sys.getenv("CANVAS_BASE_URL")

# API helpers ------------------------------------------------------------
canvas_req <- function() {
  request(base_url) %>%
    req_url_path_append("api", "v1") %>%
    req_auth_bearer_token(Sys.getenv("CANVAS_API_KEY")) %>%
    req_user_agent("UMD-course-scripts/0.1 (R httr2)")
}

# For full URLs Canvas hands back (file downloads, upload confirmations)
canvas_url_req <- function(url) {
  request(url) %>%
    req_auth_bearer_token(Sys.getenv("CANVAS_API_KEY")) %>%
    req_user_agent("UMD-course-scripts/0.1 (R httr2)")
}

# Canvas returns long lists in pages; this follows the "next" links
canvas_get_all <- function(req) {
  req %>%
    req_url_query(per_page = 100) %>%
    req_perform_iterative(
      next_req = iterate_with_link_url(rel = "next"),
      max_reqs = Inf
    ) %>%
    resps_data(\(resp) resp_body_json(resp))
}

# POST/PUT something, or just report it when dry_run is TRUE
canvas_send <- function(path_parts, body, method = "POST", label = "") {
  if (dry_run) {
    message("[dry run] would ", method, ": ", label)
    return(invisible(NULL))
  }
  canvas_req() %>%
    req_url_path_append(!!!path_parts) %>%
    req_method(method) %>%
    req_body_json(body) %>%
    req_perform() %>%
    resp_body_json()
}

# Canvas wants times in UTC, ISO 8601
to_canvas_time <- function(x) {
  format(with_tz(x, "UTC"), "%Y-%m-%dT%H:%M:%SZ")
}

# Keep titles with & or < from breaking HTML
html_escape <- function(x) {
  x %>%
    str_replace_all("&", "&amp;") %>%
    str_replace_all("<", "&lt;") %>%
    str_replace_all(">", "&gt;")
}

# "Van Dyke, Mary-José" -> "Van-Dyke_Mary-Jose"
make_folder_name <- function(sortable_name) {
  sortable_name %>%
    stringi::stri_trans_general("Latin-ASCII") %>%
    str_replace_all(",\\s*", "_") %>%
    str_replace_all("\\s+", "-") %>%
    str_replace_all("[^A-Za-z0-9_-]", "")
}

# Roster -----------------------------------------------------------------
get_roster <- function() {
  users <- canvas_req() %>%
    req_url_path_append("courses", course_id, "users") %>%
    req_url_query(`enrollment_type[]` = "student") %>%
    canvas_get_all()

  if (length(users) == 0) {
    message("No students enrolled yet.")
    return(tibble(
      user_id = integer(), name = character(), sortable_name = character(),
      folder_name = character(), folder_path = character(),
      folder_url = character()
    ))
  }

  users %>%
    map(\(u) tibble(
      user_id       = u$id,
      name          = u$name,
      sortable_name = u$sortable_name
    )) %>%
    list_rbind() %>%
    mutate(
      folder_name = make_folder_name(sortable_name),
      folder_path = str_c(talks_root, "/", folder_name),
      folder_url  = str_c(
        base_url, "/courses/", course_id, "/files/folder/", folder_path
      )
    ) %>%
    arrange(sortable_name)
}

# Canvas Files helpers ---------------------------------------------------
# Make a Canvas folder if it isn't there yet (safe to run again)
ensure_folder <- function(folder_path, locked = FALSE) {
  existing <- canvas_req() %>%
    req_url_path_append("courses", course_id, "folders", "by_path", folder_path) %>%
    req_error(is_error = \(resp) FALSE) %>%
    req_perform()

  if (resp_status(existing) == 200) {
    return(invisible(folder_path))
  }

  parent_path <- dirname(folder_path)
  if (parent_path == ".") parent_path <- "/"

  canvas_send(
    path_parts = list("courses", course_id, "folders"),
    body = list(
      name               = basename(folder_path),
      parent_folder_path = parent_path,
      locked             = locked
    ),
    label = str_c("create Canvas folder ", folder_path)
  )
  invisible(folder_path)
}

# Upload one local file into a Canvas folder (Canvas's 3-step upload)
upload_to_canvas <- function(local_path, folder_path) {
  if (dry_run) {
    message("[dry run] would upload: ", folder_path, "/", basename(local_path))
    return(invisible(local_path))
  }

  # 1: tell Canvas about the file, get a one-time upload URL
  upload_info <- canvas_req() %>%
    req_url_path_append("courses", course_id, "files") %>%
    req_body_json(list(
      name               = basename(local_path),
      size               = file.size(local_path),
      parent_folder_path = folder_path,
      on_duplicate       = "overwrite"
    )) %>%
    req_perform() %>%
    resp_body_json()

  # 2: send the file itself (no token on this request)
  sent <- request(upload_info$upload_url) %>%
    req_body_multipart(
      !!!upload_info$upload_params,
      file = curl::form_file(local_path)
    ) %>%
    req_options(followlocation = FALSE) %>%
    req_perform()

  # 3: confirm, which marks the file as available
  confirm_url <- resp_header(sent, "location")
  if (!is.null(confirm_url)) {
    canvas_url_req(confirm_url) %>% req_perform()
  }

  message("Uploaded: ", folder_path, "/", basename(local_path))
  invisible(local_path)
}
