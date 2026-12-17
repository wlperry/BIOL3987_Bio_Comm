# 00_setup.R
# Reads the course settings from course_content/settings.csv and holds the
# helper functions the other scripts share (Canvas requests, the Excel
# schedule, the course_content readers).
# Every other script starts with: source(here::here("R", "00_setup.R"))
#
# Needs CANVAS_API_KEY and CANVAS_BASE_URL in ~/.Renviron
# (usethis::edit_r_environ(), then restart R).

library(tidyverse)
library(httr2)
library(lubridate)
library(here)

# Course content files -----------------------------------------------------
# What the course is (settings, assignments, the Build your talk steps, the
# peer forms, ...) lives in CSV files in course_content/, not in this code.
# Edit them in Excel (File > Save As > "CSV UTF-8") or a text editor; the
# scripts read them every time they run. course_content/README.md says
# what each file and column means.
content_dir <- here("course_content")

# Stop with a message that says where the problem is, in Excel's terms:
#   assignments.csv, row 6 (Lightning talk slide): ...
content_stop <- function(file, row = NA, problem, what = NA) {
  where <- file
  if (!is.na(row)) where <- str_c(where, ", row ", row)
  if (!is.na(what)) where <- str_c(where, " (", what, ")")
  stop(where, ": ", problem, call. = FALSE)
}

# Read one course_content file: every column as text, blank cells as NA,
# blank rows dropped. `row` is the row number Excel shows (header = row 1).
read_content <- function(file, columns) {
  path <- file.path(content_dir, file)
  if (!file.exists(path)) {
    content_stop(file, problem = "file not found; it belongs in course_content/")
  }
  df <- read_csv(
    path,
    col_types = cols(.default = col_character()),
    na = "",
    trim_ws = TRUE,
    skip_empty_rows = FALSE,
    name_repair = "minimal",
    progress = FALSE
  )
  names(df) <- str_to_lower(str_trim(names(df)))
  df <- df[, nzchar(names(df)) & !str_starts(names(df), fixed("...")), drop = FALSE]

  text <- na.omit(unlist(df, use.names = FALSE))
  if (!all(validUTF8(c(names(df), text)))) {
    content_stop(file, problem = str_c(
      "saved in the wrong text format. In Excel use File > Save As and ",
      "choose \"CSV UTF-8\"."
    ))
  }
  missing_cols <- setdiff(columns, names(df))
  if (length(missing_cols) > 0) {
    content_stop(file, problem = str_c(
      "no column called ", str_c(missing_cols, collapse = ", "),
      " (row 1 should be: ", str_c(columns, collapse = ", "), ")"
    ))
  }
  df %>%
    mutate(row = row_number() + 1L, .before = 1) %>%
    filter(if_any(all_of(columns), \(x) !is.na(x)))
}

# "10:00", "8:00", "20:00:00", "8 pm", "8:30 PM" -> "HH:MM"; NA if not a time
parse_clock <- function(x) {
  m <- str_match(
    str_to_lower(str_trim(x)),
    "^(\\d{1,2})(?::(\\d{2}))?(?::\\d{2})?\\s*(am|pm|a\\.m\\.|p\\.m\\.)?$"
  )
  h <- suppressWarnings(as.integer(m[, 2]))
  mi <- coalesce(suppressWarnings(as.integer(m[, 3])), 0L)
  ampm <- str_remove_all(m[, 4], fixed("."))
  h <- if_else(!is.na(ampm) & ampm == "pm" & h < 12L, h + 12L, h)
  h <- if_else(!is.na(ampm) & ampm == "am" & h == 12L, 0L, h)
  ok <- !is.na(h) & h <= 23L & mi <= 59L & (!is.na(m[, 3]) | !is.na(ampm))
  if_else(ok, sprintf("%02d:%02d", h, mi), NA_character_)
}

# Settings -----------------------------------------------------------------
settings_df <- read_content("settings.csv", c("setting", "value"))
dupes <- settings_df$setting[duplicated(settings_df$setting)]
if (length(dupes) > 0) {
  content_stop("settings.csv", problem = str_c(dupes[1], " is listed twice"))
}

setting <- function(name, default = NULL) {
  hit <- settings_df %>% filter(setting == name)
  if (nrow(hit) == 0 || is.na(hit$value)) {
    if (!is.null(default)) return(default)
    content_stop("settings.csv", problem = str_c("needs a row for ", name))
  }
  hit$value
}
setting_row <- function(name) settings_df$row[settings_df$setting == name][1]
setting_time <- function(name, default = NULL) {
  value <- setting(name, default)
  clock <- parse_clock(value)
  if (is.na(clock)) {
    content_stop("settings.csv", setting_row(name), str_c(
      "'", value, "' isn't a time; use the 24-hour clock, like 10:00 or 13:30"
    ), name)
  }
  clock
}
setting_yes <- function(name, default) {
  value <- str_to_lower(setting(name, default))
  if (value %in% c("yes", "true", "y", "1")) return(TRUE)
  if (value %in% c("no", "false", "n", "0")) return(FALSE)
  content_stop("settings.csv", setting_row(name), "use yes or no", name)
}
setting_number <- function(name, default = NULL) {
  value <- suppressWarnings(as.numeric(setting(name, default)))
  if (is.na(value)) {
    content_stop("settings.csv", setting_row(name), "should be a number", name)
  }
  value
}

course_id <- setting_number("course_id")
talks_root <- setting("talks_root") # top folder in Canvas Files
class_tz <- setting("time_zone")
class_days <- setting("class_days")
class_start <- setting_time("class_start")
class_end <- setting_time("class_end")
room <- setting("room")
announce_time <- setting_time("announce_time") # the day before each talk day

# "10:00-10:50 am", "12:30-1:20 pm", "11:30 am-12:20 pm"
class_time_label <- function(from = class_start, to = class_end) {
  clock <- function(x) {
    h <- as.integer(str_sub(x, 1, 2))
    list(
      text = str_c(((h + 11L) %% 12L) + 1L, ":", str_sub(x, 4, 5)),
      ampm = if (h < 12L) "am" else "pm"
    )
  }
  a <- clock(from)
  b <- clock(to)
  if (a$ampm == b$ampm) {
    str_c(a$text, "-", b$text, " ", b$ampm)
  } else {
    str_c(a$text, " ", a$ampm, "-", b$text, " ", b$ampm)
  }
}

# The course plan: the master Excel schedule (dates, topics, videos, due
# items). Edit it in Excel, then rerun 06_course_pages.R and 08_modules.R.
course_plan_file <- setting("course_plan_file")
if (!str_starts(course_plan_file, "/|~")) {
  course_plan_file <- here(course_plan_file)
}

# Local paths. data/, student_talks/ and output/ are git-ignored because
# they hold student names and student work. Never commit them.
schedule_file <- here("data", "talk_schedule.csv")
student_talks_dir <- here("student_talks")
output_dir <- here("output")

# The assignments other scripts look for, by the key column of
# assignments.csv. 03_talk_titles.R reads titles from the "title" one.
assignment_keys <- c("title", "abstract", "poster", "slides", "talk")
assignment_columns <- c(
  "group", "name", "meetings", "days_offset", "due_time",
  "hand_in", "points", "grading", "instructions", "key"
)
keyed_df <- read_content("assignments.csv", assignment_columns) %>%
  filter(!is.na(key)) %>%
  mutate(key = str_to_lower(key))
title_assignment_name <- keyed_df$name[keyed_df$key == "title"][1]

# TRUE = change nothing in Canvas, just report. Scripts can override.
dry_run <- FALSE

base_url <- Sys.getenv("CANVAS_BASE_URL")

# API helpers ------------------------------------------------------------
# When Canvas refuses a request, show its reason, not just "HTTP 400"
canvas_error_body <- function(resp) {
  said <- tryCatch(resp_body_string(resp), error = \(e) "")
  if (!nzchar(said)) return(NULL)
  str_c("Canvas said: ", str_trunc(said, 500))
}

canvas_req <- function() {
  request(base_url) %>%
    req_url_path_append("api", "v1") %>%
    req_auth_bearer_token(Sys.getenv("CANVAS_API_KEY")) %>%
    req_user_agent("UMD-course-scripts/0.1 (R httr2)") %>%
    req_error(body = canvas_error_body)
}

# For full URLs Canvas hands back (file downloads, upload confirmations)
canvas_url_req <- function(url) {
  request(url) %>%
    req_auth_bearer_token(Sys.getenv("CANVAS_API_KEY")) %>%
    req_user_agent("UMD-course-scripts/0.1 (R httr2)") %>%
    req_error(body = canvas_error_body)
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
    req_url_path_append(paste(unlist(path_parts), collapse = "/")) %>%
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
      user_id = integer(),
      name = character(),
      sortable_name = character(),
      folder_name = character(),
      folder_path = character(),
      folder_url = character()
    ))
  }

  users %>%
    map(\(u) {
      tibble(
        user_id = u$id,
        name = u$name,
        sortable_name = u$sortable_name
      )
    }) %>%
    list_rbind() %>%
    mutate(
      folder_name = make_folder_name(sortable_name),
      folder_path = str_c(talks_root, "/", folder_name),
      folder_url = str_c(
        base_url,
        "/courses/",
        course_id,
        "/files/folder/",
        folder_path
      )
    ) %>%
    arrange(sortable_name)
}

# Canvas Files helpers ---------------------------------------------------
# Make a Canvas folder if it isn't there yet (safe to run again)
ensure_folder <- function(folder_path, locked = FALSE) {
  existing <- canvas_req() %>%
    req_url_path_append(
      "courses",
      course_id,
      "folders",
      "by_path",
      folder_path
    ) %>%
    req_error(is_error = \(resp) FALSE) %>%
    req_perform()

  if (resp_status(existing) == 200) {
    return(invisible(folder_path))
  }

  parent_path <- dirname(folder_path)
  if (parent_path == ".") {
    parent_path <- "/"
  }

  canvas_send(
    path_parts = list("courses", course_id, "folders"),
    body = list(
      name = basename(folder_path),
      parent_folder_path = parent_path,
      locked = locked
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
      name = basename(local_path),
      size = file.size(local_path),
      parent_folder_path = folder_path,
      on_duplicate = "overwrite"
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

# Course plan ------------------------------------------------------------
# The parts of the course (the Excel schedule's Phase column), from
# parts.csv: the heading each gets on the Course schedule page, and
# which part holds the talks.
read_parts <- function() {
  parts <- read_content("parts.csv", c("phase", "heading", "talk_days"))
  bad <- parts %>%
    filter(!coalesce(str_to_lower(talk_days), "") %in% c("", "yes", "no"))
  if (nrow(bad) > 0) {
    content_stop("parts.csv", bad$row[1], "talk_days should be yes or blank", bad$phase[1])
  }
  parts %>%
    transmute(
      phase,
      part_heading = coalesce(heading, phase),
      talk_day = coalesce(str_to_lower(talk_days), "") == "yes"
    )
}

# Reads the Schedule and Videos sheets of course_plan_file.
#   meetings: one row per class day (spring break and finals included,
#             with meeting = NA), plus the calendar week it falls in, its
#             part's heading, and talk_day (TRUE on talk days)
#   videos:   one row per video shown in class
read_course_plan <- function(path = course_plan_file) {
  if (!file.exists(path)) {
    content_stop("settings.csv", setting_row("course_plan_file"), str_c(
      "can't find the Excel schedule at ", path
    ), "course_plan_file")
  }
  meetings <- readxl::read_excel(path, sheet = "Schedule") %>%
    filter(!is.na(Date)) %>%
    transmute(
      date = as_date(Date),
      meeting = as.integer(`Meeting #`),
      phase = Phase,
      topic = Topic,
      due = `Items Due`,
      in_class = `In class`,
      peer_eval = `Peer evaluation`,
      prepare = `Prepare for next class`
    ) %>%
    arrange(date) %>%
    mutate(
      # Week 1 is the week of the first class; spring break keeps its number
      week_start = floor_date(date, "week", week_start = 1),
      week = as.integer((week_start - min(week_start)) / 7) + 1L
    )

  parts <- read_parts()
  unknown <- setdiff(na.omit(unique(meetings$phase)), parts$phase)
  if (length(unknown) > 0) {
    content_stop("parts.csv", problem = str_c(
      "no row for \"", unknown[1], "\", a part in the Excel schedule's ",
      "Phase column (spelled exactly the same)"
    ))
  }
  meetings <- meetings %>%
    left_join(parts, by = "phase") %>%
    mutate(talk_day = coalesce(talk_day, FALSE))

  videos <- readxl::read_excel(path, sheet = "Videos") %>%
    filter(!is.na(`Meeting #`)) %>%
    transmute(
      meeting = as.integer(`Meeting #`),
      video = Video,
      link = Link,
      length = Length,
      watch_for = `What to watch for`
    )

  list(meetings = meetings, videos = videos)
}

# "Thu Jan 14" (no leading zero on the day)
date_label <- function(x) str_c(format(x, "%a %b "), day(x))

# A meetings cell from a course_content file -> meeting numbers.
#   "2"  "6 7"  "2, 3, 7-12"  "talk days" (every class in a talk-day part)
# Excel turns "7-12" into a date, so the files use spaces: "7 8 9 10 11 12".
parse_meetings <- function(x, meetings_df, file, row, what) {
  value <- str_to_lower(str_squish(coalesce(x, "")))
  if (value == "") {
    content_stop(file, row, "meetings is blank", what)
  }
  if (value == "talk days") {
    talk <- meetings_df$meeting[meetings_df$talk_day & !is.na(meetings_df$meeting)]
    if (length(talk) == 0) {
      content_stop(file, row, str_c(
        "\"talk days\", but no part in parts.csv has talk_days = yes"
      ), what)
    }
    return(sort(talk))
  }
  tokens <- str_split_1(value, "[,;\\s]+")
  nums <- lapply(tokens, \(t) {
    if (str_detect(t, "^\\d+$")) return(as.integer(t))
    range <- str_match(t, "^(\\d+)-(\\d+)$")
    if (!is.na(range[1])) return(seq(as.integer(range[2]), as.integer(range[3])))
    hint <- if (str_detect(t, "[a-z]{3}|/")) {
      " (Excel may have turned a range into a date: type each meeting, like 7 8 9)"
    } else {
      ""
    }
    content_stop(file, row, str_c(
      "can't read meetings \"", x, "\": use meeting numbers with spaces, ",
      "like 6 7, or talk days", hint
    ), what)
  }) %>%
    unlist()
  known <- meetings_df$meeting[!is.na(meetings_df$meeting)]
  missing <- setdiff(nums, known)
  if (length(missing) > 0) {
    content_stop(file, row, str_c(
      "meeting ", missing[1], " isn't in the Excel schedule (meetings run ",
      min(known), " to ", max(known), ")"
    ), what)
  }
  unique(nums)
}

# Talk days ---------------------------------------------------------------
# talk_day_timing.csv has one block of rows per kind of talk day ("Student
# talks", "Case study: paper, talk and review"). `day` is on every row of
# its block and is what students see as that class's topic; `meetings` is
# on any one row. The block whose meetings are "talk days" covers every
# talk day that no other block names. Returns one row per talk day:
# meeting, day_label, and timing (a table of time and what).
read_talk_days <- function(meetings_df) {
  file <- "talk_day_timing.csv"
  t <- read_content(file, c("day", "meetings", "time", "what"))
  if (any(is.na(t$day))) {
    content_stop(file, t$row[is.na(t$day)][1], str_c(
      "day is blank: put the kind of day (like Student talks) on every row ",
      "of its block"
    ))
  }
  talk <- sort(meetings_df$meeting[meetings_df$talk_day & !is.na(meetings_df$meeting)])
  out <- tibble(meeting = integer(), day_label = character(), timing = list())
  default <- NULL

  for (b in split(t, factor(t$day, levels = unique(t$day)))) {
    cell <- unique(na.omit(b$meetings))
    if (length(cell) != 1) {
      content_stop(file, b$row[1], str_c(
        "put this block's meetings on one of its rows (",
        if (length(cell) == 0) "none found" else "found more than one", ")"
      ), b$day[1])
    }
    timing <- b %>% transmute(time = coalesce(time, ""), what = coalesce(what, ""))
    if (str_to_lower(str_squish(cell)) == "talk days") {
      if (!is.null(default)) {
        content_stop(file, b$row[1], str_c(
          "only one block can have meetings = talk days (\"",
          default$day, "\" already does)"
        ), b$day[1])
      }
      default <- list(day = b$day[1], timing = timing)
      next
    }
    nums <- parse_meetings(cell, meetings_df, file, b$row[1], b$day[1])
    not_talk <- setdiff(nums, talk)
    if (length(not_talk) > 0) {
      content_stop(file, b$row[1], str_c(
        "meeting ", not_talk[1], " isn't a talk day (its Phase in the Excel ",
        "schedule isn't a part with talk_days = yes in parts.csv)"
      ), b$day[1])
    }
    twice <- intersect(nums, out$meeting)
    if (length(twice) > 0) {
      content_stop(file, b$row[1], str_c(
        "meeting ", twice[1], " is already in another block"
      ), b$day[1])
    }
    out <- bind_rows(out, tibble(
      meeting = nums, day_label = b$day[1], timing = rep(list(timing), length(nums))
    ))
  }

  rest <- setdiff(talk, out$meeting)
  if (length(rest) > 0) {
    if (is.null(default)) {
      content_stop(file, problem = str_c(
        "no block covers talk day ", rest[1], ": give one block meetings = talk days"
      ))
    }
    out <- bind_rows(out, tibble(
      meeting = rest, day_label = default$day, timing = rep(list(default$timing), length(rest))
    ))
  }
  arrange(out, meeting)
}

# Assignments ------------------------------------------------------------
# assignments.csv, checked and turned into what Canvas needs. One row per
# assignment:
#   own_talk     TRUE = due dates follow each student's talk date
#   meetings     the classes it goes with (the last one sets the due date)
#   due_date, due_time ("HH:MM"), due_at (Canvas time; NA for own_talk)
#   submission_types, points_possible, grading_type: Canvas settings
#   not_graded_yet  TRUE when the points cell is blank
read_assignments <- function(plan = read_course_plan()) {
  file <- "assignments.csv"
  a <- read_content(file, assignment_columns)
  stop_at <- function(i, problem) content_stop(file, a$row[i], problem, a$name[i])

  for (i in seq_len(nrow(a))) {
    if (is.na(a$name[i])) stop_at(i, "name is blank")
    if (is.na(a$group[i])) stop_at(i, "group is blank")
  }
  dupes <- a$name[duplicated(a$name)]
  if (length(dupes) > 0) {
    stop_at(which(a$name == dupes[1])[2], "this name is used twice")
  }
  a$key <- str_to_lower(a$key)
  for (i in which(!is.na(a$key))) {
    if (!a$key[i] %in% assignment_keys) {
      stop_at(i, str_c(
        "key \"", a$key[i], "\" isn't one the scripts use (",
        str_c(assignment_keys, collapse = ", "), ")"
      ))
    }
    if (sum(a$key == a$key[i], na.rm = TRUE) > 1) {
      stop_at(i, str_c("key \"", a$key[i], "\" is used twice"))
    }
  }

  hand_in_types <- c(
    upload = "online_upload", text = "online_text_entry",
    link = "online_url", paper = "on_paper", nothing = "none"
  )
  grading_types <- c(
    "complete/incomplete" = "pass_fail", "pass/fail" = "pass_fail",
    "points" = "points", "percent" = "percent", "letter grade" = "letter_grade",
    "ungraded" = "not_graded"
  )

  rows <- lapply(seq_len(nrow(a)), \(i) {
    own_talk <- str_to_lower(str_squish(coalesce(a$meetings[i], ""))) == "own talk"
    meetings <- if (own_talk) {
      integer()
    } else {
      parse_meetings(a$meetings[i], plan$meetings, file, a$row[i], a$name[i])
    }

    offset <- suppressWarnings(as.numeric(coalesce(a$days_offset[i], "0")))
    if (is.na(offset) || offset != round(offset)) {
      stop_at(i, "days_offset should be a whole number of days, like -1 or 7")
    }

    due_word <- str_to_lower(coalesce(a$due_time[i], "start of class"))
    due_time <- case_when(
      due_word == "start of class" ~ class_start,
      due_word == "end of class" ~ class_end,
      TRUE ~ parse_clock(due_word)
    )
    if (is.na(due_time)) {
      stop_at(i, str_c(
        "due_time \"", a$due_time[i], "\" isn't a time: use start of class, ",
        "end of class, or a time like 20:00"
      ))
    }

    words <- str_split_1(str_to_lower(coalesce(a$hand_in[i], "nothing")), "\\s*(,|\\+|\\bor\\b|\\band\\b)\\s*")
    words <- words[nzchar(words)]
    if (!all(words %in% names(hand_in_types))) {
      stop_at(i, str_c(
        "hand_in \"", a$hand_in[i], "\": use upload, text, link, paper or ",
        "nothing (or two joined with \"or\", like upload or text)"
      ))
    }

    points_text <- str_to_lower(str_squish(coalesce(a$points[i], "")))
    per_class <- str_match(points_text, "^([0-9.]+) per class$")
    points <- if (points_text == "") {
      NA_real_
    } else if (!is.na(per_class[1])) {
      as.numeric(per_class[2]) * length(meetings)
    } else {
      suppressWarnings(as.numeric(points_text))
    }
    if (points_text != "" && is.na(points)) {
      stop_at(i, "points should be a number, \"2 per class\", or blank (not graded yet)")
    }

    grading_word <- str_to_lower(str_squish(coalesce(a$grading[i], "points")))
    if (!grading_word %in% names(grading_types)) {
      stop_at(i, str_c(
        "grading \"", a$grading[i], "\": use ",
        str_c(names(grading_types), collapse = ", ")
      ))
    }
    grading <- grading_types[[grading_word]]

    dates <- plan$meetings %>% filter(meeting %in% meetings) %>% arrange(date)
    due_date <- if (own_talk) as_date(NA) else max(dates$date) + days(offset)
    instructions <- coalesce(a$instructions[i], "") %>%
      str_replace_all(fixed("{dates}"), str_c(date_label(dates$date), collapse = ", "))

    tibble(
      row = a$row[i],
      group = a$group[i],
      name = a$name[i],
      key = a$key[i],
      own_talk = own_talk,
      meetings = list(meetings),
      days_offset = as.integer(offset),
      due_time = due_time,
      due_date = due_date,
      due_at = if (own_talk) {
        NA_character_
      } else {
        to_canvas_time(ymd_hm(str_c(due_date, " ", due_time), tz = class_tz))
      },
      submission_types = list(unname(hand_in_types[unique(words)])),
      not_graded_yet = is.na(points) && grading != "not_graded",
      grading_type = if (is.na(points)) "not_graded" else grading,
      points_possible = if (grading == "not_graded") 0 else coalesce(points, 0),
      instructions = instructions
    )
  })
  list_rbind(rows)
}

# Every assignment in the Canvas course, with the settings the scripts use
get_assignments <- function() {
  a <- canvas_req() %>%
    req_url_path_append("courses", course_id, "assignments") %>%
    canvas_get_all()
  tibble(
    assignment_id = map_chr(a, \(x) as.character(x$id)),
    name = map_chr(a, "name"),
    due_at_old = map_chr(a, \(x) x$due_at %||% NA_character_),
    points_old = map_dbl(a, \(x) x$points_possible %||% NA_real_),
    grading_old = map_chr(a, \(x) x$grading_type %||% NA_character_),
    group_old = map_chr(a, \(x) as.character(x$assignment_group_id %||% NA)),
    description_old = map_chr(a, \(x) x$description %||% NA_character_)
  )
}

# Stop before changing anything if Canvas has two assignments with a name
# the course files use: the scripts match assignments by name.
check_unique_names <- function(canvas_df, names) {
  dupes <- canvas_df %>%
    filter(name %in% names) %>%
    group_by(name) %>%
    filter(n() > 1) %>%
    summarise(ids = str_c(assignment_id, collapse = ", "), .groups = "drop")
  if (nrow(dupes) > 0) {
    stop(
      "Canvas has more than one assignment named ",
      str_c("'", dupes$name, "' (ids ", dupes$ids, ")", collapse = "; "),
      ". The scripts match assignments by name: delete the extra one in ",
      "Canvas, then rerun.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

# Canvas ids of the keyed assignments, e.g. get_assignment_ids(c("abstract",
# "poster", "slides")) -> c(abstract = "5797771", ...)
get_assignment_ids <- function(keys) {
  wanted <- keyed_df %>% filter(key %in% keys)
  lost <- setdiff(keys, wanted$key)
  if (length(lost) > 0) {
    content_stop("assignments.csv", problem = str_c(
      "no row has key ", str_c(lost, collapse = ", ")
    ))
  }
  canvas_df <- get_assignments()
  check_unique_names(canvas_df, wanted$name)
  ids <- canvas_df$assignment_id[match(wanted$name, canvas_df$name)]
  if (any(is.na(ids))) {
    stop(
      "Not in Canvas yet: ", str_c(wanted$name[is.na(ids)], collapse = ", "),
      ". Run 07_assignments.R first.",
      call. = FALSE
    )
  }
  set_names(ids, wanted$key)[keys]
}

# Canvas pages -----------------------------------------------------------
# Every page in the course: its url slug and title
get_pages <- function() {
  pages <- canvas_req() %>%
    req_url_path_append("courses", course_id, "pages") %>%
    canvas_get_all()
  tibble(
    page_url = map_chr(pages, "url", .default = NA_character_),
    page_title = map_chr(pages, "title", .default = NA_character_)
  )
}

# Roughly how Canvas turns a new page's title into its url slug
slugify <- function(x) {
  x %>%
    stringi::stri_trans_general("Latin-ASCII") %>%
    str_to_lower() %>%
    str_replace_all("[^a-z0-9]+", "-") %>%
    str_remove_all("^-|-$")
}

# Create a page, or update the existing page whose title matches `match`
# (a regular expression), so reruns never make duplicates. Returns the
# page's url slug (a best guess when dry_run is TRUE and it's new).
upsert_page <- function(title, body_html, match, pages_df, published = TRUE) {
  hit <- pages_df %>% filter(str_detect(page_title, match))
  if (nrow(hit) > 1) {
    warning("More than one page matches '", match, "'; updating the first")
  }
  body <- list(wiki_page = list(
    title = title,
    body = body_html,
    published = published
  ))

  if (nrow(hit) >= 1) {
    res <- canvas_send(
      path_parts = list("courses", course_id, "pages", hit$page_url[1]),
      body = body,
      method = "PUT",
      label = str_c("update page: ", title)
    )
    res$url %||% hit$page_url[1]
  } else {
    res <- canvas_send(
      path_parts = list("courses", course_id, "pages"),
      body = body,
      label = str_c("create page: ", title)
    )
    res$url %||% slugify(title)
  }
}
