# 06_course_pages.R
# Builds the student-facing course pages in Canvas from the master Excel
# schedule (course_plan_file in course_content/settings.csv):
#   1. one page per week ("Week 03: Tue Jan 26 and Thu Jan 28"): for each
#      class, what's due, what we'll do, the videos and what to watch for,
#      the peer feedback, and what to prepare
#   2. "Course schedule": every class day, linked to its week
#   3. "Build your talk": the steps from idea to talk, linked to weeks
# Instructor-only columns of the spreadsheet (minute plans, Talk Days,
# Due Dates) are not used. The rest comes from course_content/:
#   roadmap.csv          the steps on the Build your talk page
#   parts.csv            the part headings on the Course schedule page
#   talk_day_timing.csv  each kind of talk day: its name (shown as the
#                        topic) and "How the class runs"
#   settings.csv         class days, times, room, Build your talk intro
#
# Edit the spreadsheet in Excel, or those files, then rerun. Pages are
# matched by title ("Week 03", "Course schedule", "Build your talk"), so
# reruns update them in place. Then run 08_modules.R to put them into weekly modules.
# Previews of every page go to output/course_pages/ (git-ignored).

source(here::here("R", "00_setup.R"))

# TRUE = report only; FALSE = actually create/update pages in Canvas
dry_run <- FALSE

schedule_title <- "Course schedule"
roadmap_title <- "Build your talk"

# 1. Read the plan --------------------------------------------------------
plan <- read_course_plan()

# Each talk day's name ("Student talks", "Case study: ...") and timing
talk_days_df <- read_talk_days(plan$meetings)
plan$meetings <- plan$meetings %>%
  left_join(talk_days_df, by = "meeting")

# The steps on the "Build your talk" page, from roadmap.csv
roadmap <- read_content("roadmap.csv", c("step", "meetings", "what_you_make"))
if (any(is.na(roadmap$step))) {
  content_stop("roadmap.csv", roadmap$row[is.na(roadmap$step)][1], "step is blank")
}
roadmap$meetings <- lapply(seq_len(nrow(roadmap)), \(i) {
  parse_meetings(roadmap$meetings[i], plan$meetings, "roadmap.csv", roadmap$row[i], roadmap$step[i])
})
roadmap$what_you_make <- coalesce(roadmap$what_you_make, "")

classes_df <- plan$meetings %>%
  filter(!is.na(meeting)) %>%
  mutate(
    student_topic = if_else(talk_day, day_label, topic),
    # Speaker numbers mean nothing to students: say it by date instead
    due = due %>%
      str_replace(
        "Final abstract \\+ flyer: Speakers? [0-9]+(-[0-9]+)?",
        "If your talk is one week from today: final abstract and flyer"
      ),
    prepare = prepare %>%
      str_replace(
        "Speakers? [0-9]+(-[0-9]+)?: (final )?slides by 8 pm the day before",
        "Next class's speakers: final slides by 8 pm the night before"
      ),
    week_label = str_c("Week ", sprintf("%02d", week))
  )

weeks_df <- classes_df %>%
  group_by(week, week_label) %>%
  summarise(
    days = str_c(date_label(date), collapse = " and "),
    .groups = "drop"
  ) %>%
  mutate(page_title = str_c(week_label, ": ", days))

# Videos for students: drop the "show the first ~20 min" notes from the
# title and turn "63:42 (show ~20)" into a plain sentence
videos_df <- plan$videos %>%
  mutate(
    video = str_remove(video, ":\\s*(show|pick) .*$"),
    show_min = str_match(length, "\\(show ~(\\d+)\\)")[, 2],
    full_len = str_remove(length, "\\s*\\(show.*\\)$"),
    length_text = if_else(
      is.na(show_min),
      full_len,
      str_c(full_len, "; we watch about ", show_min, " minutes in class")
    )
  )

# Speakers on each talk day, from data/talk_schedule.csv (once dates are in)
speakers_df <- tibble(
  talk_date = as_date(character()),
  display_name = character(),
  title = character()
)
if (file.exists(schedule_file)) {
  talk_csv <- read_csv(
    schedule_file,
    col_types = cols(.default = col_character())
  )
  if (!"title_override" %in% names(talk_csv)) {
    talk_csv$title_override <- NA_character_
  }
  speakers_df <- talk_csv %>%
    filter(!is.na(talk_date)) %>%
    transmute(
      talk_date = ymd(talk_date),
      # "Last, First" -> "First Last"
      display_name = str_replace(speaker, "^(.*), (.*)$", "\\2 \\1"),
      title = coalesce(title_override, talk_title)
    )
}

# 2. Page addresses -------------------------------------------------------
# Links between pages need each page's url. Existing pages keep theirs;
# new ones get the url Canvas will give them.
pages_df <- get_pages()

url_for <- function(match, title) {
  hit <- pages_df %>% filter(str_detect(page_title, match))
  if (nrow(hit) > 0) hit$page_url[1] else slugify(title)
}
page_link <- function(url, text) {
  str_c('<a href="/courses/', course_id, "/pages/", url, '">', text, "</a>")
}

schedule_url <- url_for(str_c("^", schedule_title, "$"), schedule_title)
roadmap_url <- url_for(str_c("^", roadmap_title, "$"), roadmap_title)
talks_url <- "talks" # made by 04_talk_schedule.R

weeks_df <- weeks_df %>%
  mutate(
    match = str_c("^", week_label, "\\b"),
    page_url = map2_chr(match, page_title, url_for)
  )

# 3. Weekly pages ---------------------------------------------------------
# "How the class runs" on a talk day, from talk_day_timing.csv
timing_html <- function(timing) {
  str_c(
    "<table border=\"1\" cellpadding=\"6\" style=\"border-collapse: collapse;\">",
    "<tbody>",
    str_c(
      "<tr><td>",
      html_escape(timing$time),
      "</td><td>",
      html_escape(timing$what),
      "</td></tr>",
      collapse = ""
    ),
    "</tbody></table>"
  )
}

line_html <- function(label, text) {
  if (is.na(text) || text == "") {
    return("")
  }
  str_c("<p><strong>", label, ":</strong> ", html_escape(text), "</p>")
}

class_html <- function(
  meeting,
  date,
  student_topic,
  talk_day,
  due,
  in_class,
  peer_eval,
  prepare,
  timing,
  ...
) {
  vids <- videos_df %>% filter(meeting == !!meeting)
  videos_html <- if (nrow(vids) == 0) {
    ""
  } else {
    str_c(
      "<p><strong>Videos we watch in class:</strong></p><ul>",
      str_c(
        "<li><a href=\"",
        vids$link,
        "\" target=\"_blank\">",
        html_escape(vids$video),
        "</a> (",
        vids$length_text,
        ")<br>",
        "<em>Watch for:</em> ",
        html_escape(vids$watch_for),
        "</li>",
        collapse = ""
      ),
      "</ul>"
    )
  }

  speakers_html <- ""
  if (talk_day) {
    today <- speakers_df %>% filter(talk_date == date)
    speakers_html <- if (nrow(today) == 0) {
      str_c(
        "<p>Speakers and titles are on the ",
        page_link(talks_url, "Talks page"),
        ".</p>"
      )
    } else {
      str_c(
        "<p><strong>Speakers:</strong></p><ul>",
        str_c(
          "<li>",
          html_escape(today$display_name),
          ": ",
          html_escape(today$title),
          "</li>",
          collapse = ""
        ),
        "</ul><p>Abstracts, flyers and Q&amp;A are on the ",
        page_link(talks_url, "Talks page"),
        ".</p>"
      )
    }
    speakers_html <- str_c(
      speakers_html,
      "<p><strong>How the class runs:</strong></p>",
      timing_html(timing)
    )
  }

  str_c(
    "<h2>",
    date_label(date),
    ": ",
    html_escape(student_topic),
    "</h2>",
    line_html("Due at the start of class", due %|% "Nothing"),
    speakers_html,
    if (talk_day) "" else line_html("What we'll do", in_class),
    videos_html,
    line_html("Peer feedback", peer_eval),
    line_html("Before next class", prepare)
  )
}

# NA-safe default for text
`%|%` <- function(x, y) if (is.na(x) || x == "") y else x

week_body <- function(week) {
  this_week <- classes_df %>% filter(week == !!week)
  str_c(
    "<p>Class meets ",
    class_time_label(),
    ", ",
    room,
    ". ",
    page_link(roadmap_url, roadmap_title),
    " | ",
    page_link(schedule_url, schedule_title),
    "</p>",
    str_c(pmap_chr(this_week, class_html), collapse = "<hr>")
  )
}

preview_dir <- file.path(output_dir, "course_pages")
dir.create(preview_dir, recursive = TRUE, showWarnings = FALSE)
write_preview <- function(html, file, title) {
  write_file(
    str_c(
      "<html><head><meta charset=\"utf-8\"><title>",
      title,
      "</title></head><body style=\"max-width: 50em; font-family: sans-serif;\">",
      "<h1>",
      title,
      "</h1>",
      html,
      "</body></html>"
    ),
    file.path(preview_dir, file)
  )
}

weeks_df <- weeks_df %>%
  mutate(body = map_chr(week, week_body))

weeks_df %>%
  select(week_label, page_title, body) %>%
  pwalk(\(week_label, page_title, body) {
    write_preview(body, str_c(slugify(week_label), ".html"), page_title)
  })

weeks_df$page_url <- pmap_chr(
  weeks_df %>% select(page_title, body, match),
  \(page_title, body, match) upsert_page(page_title, body, match, pages_df)
)

# 4. Course schedule page -------------------------------------------------
# A heading row (from parts.csv) wherever a new part of the course starts
schedule_rows <- plan$meetings %>%
  left_join(weeks_df %>% select(week, page_url), by = "week") %>%
  mutate(
    shown_topic = if_else(talk_day, day_label, topic),
    due = classes_df$due[match(meeting, classes_df$meeting)] %>% coalesce(""),
    part = phase
  ) %>%
  fill(part) %>%
  mutate(
    new_part = !is.na(phase) & phase != lag(part, default = ""),
    header = if_else(
      new_part,
      str_c(
        "<tr><th colspan=\"4\" style=\"text-align: left; background: #f2f2f2;\">",
        html_escape(part_heading),
        "</th></tr>"
      ),
      ""
    ),
    topic_cell = if_else(
      is.na(meeting),
      str_c("<em>", html_escape(shown_topic), "</em>"),
      page_link(page_url, html_escape(shown_topic))
    ),
    row_html = str_c(
      header,
      "<tr><td>",
      week,
      "</td><td>",
      date_label(date),
      "</td><td>",
      topic_cell,
      "</td><td>",
      html_escape(due),
      "</td></tr>"
    )
  )

schedule_html <- str_c(
  "<p>",
  class_days,
  ", ",
  class_time_label(),
  ", ",
  room,
  ". Click a topic for that week's page: videos, what's due and what to ",
  "prepare. See ",
  page_link(roadmap_url, roadmap_title),
  " for how the pieces fit together.</p>",
  "<table style=\"width: 100%; border-collapse: collapse;\" border=\"1\" cellpadding=\"6\">",
  "<thead><tr><th>Week</th><th>Date</th><th>Topic</th>",
  "<th>Due at the start of class</th></tr></thead><tbody>",
  str_c(schedule_rows$row_html, collapse = "\n"),
  "</tbody></table>",
  "<p><em>Updated ",
  format(now(tzone = class_tz), "%B %d, %Y"),
  "</em></p>"
)
write_preview(schedule_html, "course-schedule.html", schedule_title)
schedule_url <- upsert_page(
  schedule_title,
  schedule_html,
  str_c("^", schedule_title, "$"),
  pages_df
)

# 5. Build your talk page -------------------------------------------------
week_of_meeting <- classes_df %>%
  left_join(weeks_df %>% select(week, page_url), by = "week") %>%
  select(meeting, date, week, page_url)

when_html <- function(meetings) {
  m <- week_of_meeting %>% filter(meeting %in% meetings) %>% arrange(date)
  if (nrow(m) > 4) {
    # The talk days: one range, not eight links
    return(str_c(
      date_label(min(m$date)),
      " to ",
      date_label(max(m$date)),
      " (",
      page_link(talks_url, "Talks page"),
      ")"
    ))
  }
  str_c(page_link(m$page_url, date_label(m$date)), collapse = ", ")
}

# The intro: the build_your_talk_intro rows of settings.csv, in order
intro <- settings_df %>%
  filter(str_starts(setting, "build_your_talk_intro"), !is.na(value))

roadmap_html <- str_c(
  str_c("<p>", html_escape(intro$value), "</p>", collapse = ""),
  "<table style=\"width: 100%; border-collapse: collapse;\" border=\"1\" cellpadding=\"6\">",
  "<thead><tr><th>Step</th><th>What you make</th><th>When</th></tr></thead><tbody>",
  str_c(
    "<tr><td><strong>",
    seq_len(nrow(roadmap)),
    ". ",
    html_escape(roadmap$step),
    "</strong></td><td>",
    html_escape(roadmap$what_you_make),
    "</td><td>",
    map_chr(roadmap$meetings, when_html),
    "</td></tr>",
    collapse = "\n"
  ),
  "</tbody></table>",
  "<p>Full dates: ",
  page_link(schedule_url, schedule_title),
  ".</p>"
)
write_preview(roadmap_html, "build-your-talk.html", roadmap_title)
upsert_page(
  roadmap_title,
  roadmap_html,
  str_c("^", roadmap_title, "$"),
  pages_df
)

message(
  "Done. dry_run = ",
  dry_run,
  ". ",
  nrow(weeks_df),
  " weekly pages + ",
  "schedule + roadmap. Previews: ",
  preview_dir
)
