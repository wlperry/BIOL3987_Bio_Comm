# 04_talk_schedule.R
# data/talk_schedule.csv drives the Canvas site:
#   1. a calendar event for every talk
#   2. a Q&A discussion for every talk, opening when the talk starts
#   3. an announcement at 9:00 am the day before each class
#   4. the "Talks" page: date, speaker, title, materials, Q&A links
#
# Run 03_talk_titles.R first to pull in the newest titles.
#
# Rows need both talk_date and a title (talk_title or title_override),
# so you can fill the schedule in gradually.
#
# Rerun any time. Each speaker's calendar event and Q&A discussion are
# matched by the speaker's name, so a changed title or date UPDATES the
# existing item instead of creating a duplicate. Scheduled announcements
# that haven't gone out yet are updated too.
#
# Not handled automatically: if you clear a talk's date, or move every
# talk off a class day, delete the leftover event/announcement in Canvas.

source(here::here("R", "00_setup.R"))

# TRUE = report only; FALSE = actually create/update things in Canvas
dry_run <- FALSE

# 1. Schedule + roster ---------------------------------------------------
students_df <- get_roster()

schedule_df <- read_csv(
  schedule_file,
  col_types = cols(.default = col_character())
)
if (!"title_override" %in% names(schedule_df)) {
  schedule_df <- schedule_df %>% mutate(title_override = NA_character_)
}

schedule_df <- schedule_df %>%
  mutate(talk_title = coalesce(title_override, talk_title))

skipped_df <- schedule_df %>% filter(is.na(talk_date) | is.na(talk_title))
message(nrow(skipped_df), " row(s) still need a date or title; skipped for now")

talks_df <- schedule_df %>%
  filter(!is.na(talk_date), !is.na(talk_title)) %>%
  select(talk_date, speaker, talk_title) %>%
  mutate(talk_date = ymd(talk_date)) %>%
  left_join(students_df, by = c("speaker" = "sortable_name")) %>%
  mutate(
    display_name = coalesce(name, speaker),
    start_at = ymd_hm(str_c(talk_date, " ", class_start), tz = class_tz),
    end_at = ymd_hm(str_c(talk_date, " ", class_end), tz = class_tz),
    start_utc = to_canvas_time(start_at),
    date_label = format(talk_date, "%a %b %d"),
    # Titles start with the speaker's name: that's how reruns find them
    event_title = str_c("Talk: ", display_name, " - ", talk_title),
    discussion_title = str_c("Q&A with ", display_name, ": ", talk_title)
  ) %>%
  arrange(start_at)

# Speakers not matched to the roster get no folder link
talks_df %>% filter(is.na(user_id)) %>% select(talk_date, speaker)

# 2. Calendar events -----------------------------------------------------
event_body <- function(
  event_title,
  start_at,
  end_at,
  talk_title,
  display_name
) {
  list(
    calendar_event = list(
      context_code = str_c("course_", course_id),
      title = event_title,
      start_at = to_canvas_time(start_at),
      end_at = to_canvas_time(end_at),
      location_name = room,
      description = str_c(
        "<p>",
        html_escape(display_name),
        " presents <em>",
        html_escape(talk_title),
        "</em>.</p>"
      )
    )
  )
}

existing_events <- canvas_req() %>%
  req_url_path_append("calendar_events") %>%
  req_url_query(
    `context_codes[]` = str_c("course_", course_id),
    all_events = "true"
  ) %>%
  canvas_get_all()

existing_events_df <- tibble(
  event_id = map_chr(existing_events, \(e) as.character(e$id)),
  event_title_old = map_chr(existing_events, "title"),
  start_old = map_chr(existing_events, \(e) e$start_at %||% NA_character_)
) %>%
  mutate(display_name = str_match(event_title_old, "^Talk: (.+?) - ")[, 2]) %>%
  filter(!is.na(display_name)) %>%
  distinct(display_name, .keep_all = TRUE)

events_df <- talks_df %>%
  left_join(existing_events_df, by = "display_name")

# New talks: create
events_df %>%
  filter(is.na(event_id)) %>%
  select(event_title, start_at, end_at, talk_title, display_name) %>%
  pwalk(\(event_title, start_at, end_at, talk_title, display_name) {
    canvas_send(
      path_parts = list("calendar_events"),
      body = event_body(
        event_title,
        start_at,
        end_at,
        talk_title,
        display_name
      ),
      label = str_c("create calendar event: ", event_title)
    )
  })

# Title or date changed: update in place
events_df %>%
  filter(
    !is.na(event_id),
    event_title != event_title_old | start_utc != start_old
  ) %>%
  select(event_id, event_title, start_at, end_at, talk_title, display_name) %>%
  pwalk(\(event_id, event_title, start_at, end_at, talk_title, display_name) {
    canvas_send(
      path_parts = list("calendar_events", event_id),
      body = event_body(
        event_title,
        start_at,
        end_at,
        talk_title,
        display_name
      ),
      method = "PUT",
      label = str_c("update calendar event: ", event_title)
    )
  })

# 3. Q&A discussion for each talk ----------------------------------------
discussion_body <- function(
  discussion_title,
  display_name,
  talk_title,
  start_at,
  folder_url
) {
  compact(list(
    title = discussion_title,
    message = str_c(
      "<p>Questions and comments for <strong>",
      html_escape(display_name),
      "</strong> on <em>",
      html_escape(talk_title),
      "</em>.</p>",
      "<p>Post one question or one thing you learned. ",
      "Reply to at least one classmate.</p>",
      if_else(
        is.na(folder_url),
        "",
        str_c(
          '<p><a href="',
          folder_url,
          '">Abstract, flyer and slides</a></p>'
        )
      )
    ),
    discussion_type = "threaded",
    published = TRUE,
    # opens when the talk starts (if that's still in the future)
    delayed_post_at = if (start_at > now()) to_canvas_time(start_at) else NULL
  ))
}

get_discussions <- function() {
  topics <- canvas_req() %>%
    req_url_path_append("courses", course_id, "discussion_topics") %>%
    canvas_get_all()

  tibble(
    topic_id = map_chr(topics, \(d) as.character(d$id)),
    discussion_title_old = map_chr(topics, "title"),
    discussion_url = map_chr(topics, "html_url")
  ) %>%
    mutate(
      display_name = str_match(discussion_title_old, "^Q&A with (.+?): ")[, 2]
    ) %>%
    filter(!is.na(display_name)) %>%
    distinct(display_name, .keep_all = TRUE)
}

discussions_now_df <- talks_df %>%
  left_join(get_discussions(), by = "display_name")

# New talks: create
discussions_now_df %>%
  filter(is.na(topic_id)) %>%
  select(discussion_title, display_name, talk_title, start_at, folder_url) %>%
  pwalk(\(discussion_title, display_name, talk_title, start_at, folder_url) {
    canvas_send(
      path_parts = list("courses", course_id, "discussion_topics"),
      body = discussion_body(
        discussion_title,
        display_name,
        talk_title,
        start_at,
        folder_url
      ),
      label = str_c("create discussion: ", discussion_title)
    )
  })

# Title changed: update in place (students' posts are kept)
discussions_now_df %>%
  filter(!is.na(topic_id), discussion_title != discussion_title_old) %>%
  select(
    topic_id,
    discussion_title,
    display_name,
    talk_title,
    start_at,
    folder_url
  ) %>%
  pwalk(\(
    topic_id,
    discussion_title,
    display_name,
    talk_title,
    start_at,
    folder_url
  ) {
    canvas_send(
      path_parts = list("courses", course_id, "discussion_topics", topic_id),
      body = discussion_body(
        discussion_title,
        display_name,
        talk_title,
        start_at,
        folder_url
      ),
      method = "PUT",
      label = str_c("update discussion: ", discussion_title)
    )
  })

# 4. Announcement the day before each class ------------------------------
existing_announcements <- canvas_req() %>%
  req_url_path_append("courses", course_id, "discussion_topics") %>%
  req_url_query(only_announcements = "true") %>%
  canvas_get_all()

existing_announcements_df <- tibble(
  announcement_id = map_chr(existing_announcements, \(a) as.character(a$id)),
  title = map_chr(existing_announcements, "title")
) %>%
  distinct(title, .keep_all = TRUE)

announce_df <- talks_df %>%
  group_by(talk_date) %>%
  summarise(
    talk_items = str_c(
      "<li><strong>",
      html_escape(display_name),
      "</strong>: <em>",
      html_escape(talk_title),
      "</em></li>",
      collapse = ""
    ),
    .groups = "drop"
  ) %>%
  mutate(
    post_at = ymd_hm(
      str_c(talk_date - days(1), " ", announce_time),
      tz = class_tz
    ),
    title = str_c(
      "Coming up ",
      format(talk_date, "%A, %B %d"),
      ": student talks"
    ),
    message = str_c(
      "<p>Talks this ",
      format(talk_date, "%A"),
      " at 10:00 am:</p>",
      "<ul>",
      talk_items,
      "</ul>",
      "<p>Read the abstracts and look at the flyers before class. ",
      "Everything is on the <strong>Talks</strong> page.</p>"
    )
  ) %>%
  # only announcements that haven't gone out yet
  filter(post_at > now()) %>%
  left_join(existing_announcements_df, by = "title")

announcement_body <- function(title, message, post_at) {
  list(
    title = title,
    message = message,
    is_announcement = TRUE,
    published = TRUE,
    delayed_post_at = to_canvas_time(post_at)
  )
}

# Create new ones
announce_df %>%
  filter(is.na(announcement_id)) %>%
  select(title, message, post_at) %>%
  pwalk(\(title, message, post_at) {
    canvas_send(
      path_parts = list("courses", course_id, "discussion_topics"),
      body = announcement_body(title, message, post_at),
      label = str_c("create announcement for ", format(post_at), ": ", title)
    )
  })

# Refresh scheduled ones, so they list the current titles
announce_df %>%
  filter(!is.na(announcement_id)) %>%
  select(announcement_id, title, message, post_at) %>%
  pwalk(\(announcement_id, title, message, post_at) {
    canvas_send(
      path_parts = list(
        "courses",
        course_id,
        "discussion_topics",
        announcement_id
      ),
      body = announcement_body(title, message, post_at),
      method = "PUT",
      label = str_c("refresh scheduled announcement: ", title)
    )
  })

# 5. The Talks page ------------------------------------------------------
# Re-read discussions so newly created ones have links
discussion_links_df <- get_discussions() %>%
  select(display_name, discussion_url)

talks_rows <- talks_df %>%
  left_join(discussion_links_df, by = "display_name") %>%
  mutate(
    materials_link = if_else(
      is.na(user_id),
      "",
      str_c('<a href="', folder_url, '">Materials</a>')
    ),
    qa_link = if_else(
      is.na(discussion_url),
      "",
      str_c('<a href="', discussion_url, '">Q&amp;A</a>')
    ),
    row_html = str_c(
      "<tr><td>",
      date_label,
      "</td><td>",
      html_escape(display_name),
      "</td><td>",
      html_escape(talk_title),
      "</td><td>",
      materials_link,
      "</td><td>",
      qa_link,
      "</td></tr>"
    )
  ) %>%
  pull(row_html) %>%
  str_c(collapse = "\n")

talks_page_html <- str_c(
  "<h2>Talk schedule</h2>",
  "<p>Tuesdays and Thursdays, 10:00 to 10:50 am, ",
  room,
  ".</p>",
  "<p><strong>Materials</strong> holds each speaker's abstract, poster or flyer, ",
  "and slides. <strong>Q&amp;A</strong> opens when the talk starts.</p>",
  '<table style="width: 100%; border-collapse: collapse;" border="1" cellpadding="6">',
  "<thead><tr><th>Date</th><th>Speaker</th><th>Title</th>",
  "<th>Materials</th><th>Q&amp;A</th></tr></thead>",
  "<tbody>",
  talks_rows,
  "</tbody></table>",
  "<p><em>Updated ",
  format(now(tzone = class_tz), "%B %d, %Y"),
  "</em></p>"
)

# Look at it locally first
dir.create(output_dir, showWarnings = FALSE)
write_file(talks_page_html, file.path(output_dir, "talks_page_preview.html"))

talks_page_exists <- canvas_req() %>%
  req_url_path_append("courses", course_id, "pages", "talks") %>%
  req_error(is_error = \(resp) FALSE) %>%
  req_perform() %>%
  resp_status() ==
  200

page_body <- list(
  wiki_page = list(
    title = "Talks",
    body = talks_page_html,
    published = TRUE
  )
)

if (talks_page_exists) {
  canvas_send(
    path_parts = list("courses", course_id, "pages", "talks"),
    body = page_body,
    method = "PUT",
    label = "update Talks page"
  )
} else {
  canvas_send(
    path_parts = list("courses", course_id, "pages"),
    body = page_body,
    method = "POST",
    label = "create Talks page"
  )
}

message("Done. dry_run = ", dry_run)
