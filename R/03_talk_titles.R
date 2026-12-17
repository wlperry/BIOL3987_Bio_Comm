# 03_talk_titles.R
# Students submit their talk title to a "Talk title" assignment in Canvas
# and can resubmit whenever it changes. This script:
#   1. creates that assignment the first time (ungraded, text entry,
#      unlimited resubmissions)
#   2. reads each student's NEWEST submission
#   3. copies the title into talk_title in data/talk_schedule.csv
#      and prints what changed
#
# Run it as often as you like, e.g. before each run of 04_talk_schedule.R,
# which then pushes the new titles to the calendar, discussions and
# Talks page.
#
# Want a different title than the student's? Type it in title_override
# in the CSV; that always wins.

source(here::here("R", "00_setup.R"))

# Only matters the first time, when the assignment gets created.
# The CSV on your Mac is updated either way.
dry_run <- FALSE

students_df <- get_roster()

# 1. Find or create the "Talk title" assignment --------------------------
find_assignment <- function(assignment_name) {
  canvas_req() %>%
    req_url_path_append("courses", course_id, "assignments") %>%
    req_url_query(search_term = assignment_name) %>%
    canvas_get_all() %>%
    keep(\(a) a$name == assignment_name) %>%
    pluck(1)
}

title_assignment <- find_assignment(title_assignment_name)

if (is.null(title_assignment)) {
  title_assignment <- canvas_send(
    path_parts = list("courses", course_id, "assignments"),
    body = list(
      assignment = list(
        name = title_assignment_name,
        description = str_c(
          "<p>Type the title of your talk on the <strong>first line</strong> ",
          "and submit. Nothing else is needed.</p>",
          "<p>If your title changes, just submit again. Your newest title ",
          "is used everywhere on the course site: the Talks page, the ",
          "calendar, and your Q&amp;A discussion.</p>"
        ),
        submission_types = list("online_text_entry"),
        grading_type = "not_graded",
        points_possible = 0,
        published = TRUE
      )
    ),
    label = str_c("create assignment '", title_assignment_name, "'")
  )
}

if (is.null(title_assignment)) {
  stop(
    "The '",
    title_assignment_name,
    "' assignment doesn't exist yet. ",
    "Set dry_run <- FALSE and run again to create it."
  )
}

title_assignment$html_url

# 2. Read the newest submission from each student ------------------------
# Canvas returns the latest attempt for each student.
# Turn the submitted HTML into plain text and keep the first real line.
html_to_title <- function(body) {
  body %>%
    str_replace_all("(?i)<br\\s*/?>|</p>|</div>|</h[1-6]>", "\n") %>%
    map_chr(\(b) {
      xml2::xml_text(xml2::read_html(str_c("<div>", b, "</div>")))
    }) %>%
    str_split("\n") %>%
    map_chr(\(lines) {
      lines %>%
        str_squish() %>%
        discard(\(l) l == "") %>%
        first(default = NA_character_)
    }) %>%
    str_remove(regex("^(talk\\s+)?title\\s*:\\s*", ignore_case = TRUE)) %>%
    str_remove_all("^[\"“”']+|[\"“”']+$") %>%
    str_squish()
}

submissions <- canvas_req() %>%
  req_url_path_append(
    "courses",
    course_id,
    "assignments",
    title_assignment$id,
    "submissions"
  ) %>%
  canvas_get_all() %>%
  keep(\(s) !is.null(s$body) && nzchar(s$body))

titles_df <- if (length(submissions) == 0) {
  tibble(user_id = integer(), body = character(), submitted_at = character())
} else {
  submissions %>%
    map(\(s) {
      tibble(
        user_id = s$user_id,
        body = s$body,
        submitted_at = s$submitted_at %||% NA_character_
      )
    }) %>%
    list_rbind()
}

titles_df <- titles_df %>%
  mutate(submitted_title = html_to_title(body)) %>%
  filter(!is.na(submitted_title), submitted_title != "") %>%
  inner_join(
    students_df %>% select(user_id, speaker = sortable_name),
    by = "user_id"
  )

message(
  nrow(titles_df),
  " of ",
  nrow(students_df),
  " students have submitted a title"
)

# 3. Update the schedule CSV ---------------------------------------------
schedule_df <- read_csv(
  schedule_file,
  col_types = cols(.default = col_character())
)

if (!"title_override" %in% names(schedule_df)) {
  schedule_df <- schedule_df %>% mutate(title_override = NA_character_)
}

# Submitted but not in the CSV? Run 02_sync_roster.R first.
titles_df %>%
  filter(!speaker %in% schedule_df$speaker) %>%
  select(speaker, submitted_title)

updated_df <- schedule_df %>%
  left_join(titles_df %>% select(speaker, submitted_title), by = "speaker") %>%
  mutate(
    talk_title_new = coalesce(title_override, submitted_title, talk_title)
  )

# What changed since last time
changes_df <- updated_df %>%
  filter(
    !is.na(talk_title_new),
    is.na(talk_title) | talk_title != talk_title_new
  ) %>%
  select(speaker, old_title = talk_title, new_title = talk_title_new)

changes_df

# Still no title
updated_df %>%
  filter(is.na(talk_title_new)) %>%
  select(speaker)

updated_df %>%
  mutate(talk_title = talk_title_new) %>%
  select(-submitted_title, -talk_title_new) %>%
  select(
    talk_date,
    speaker,
    folder_name,
    talk_title,
    title_override,
    everything()
  ) %>%
  write_csv(schedule_file, na = "")

message(nrow(changes_df), " title(s) updated in data/talk_schedule.csv")
