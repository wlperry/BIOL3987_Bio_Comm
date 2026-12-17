# 08_modules.R
# One Canvas module per week, built from the master Excel schedule:
#   "Start here"  Build your talk, Course schedule, Talks
#   "Your talk"   the "own talk" assignments in assignments.csv (final
#                 abstract, flyer and slides, talk): each student's due
#                 dates follow their talk date
#   "Week 03: Tue Jan 26 and Thu Jan 28"
#       the week's page (from 06_course_pages.R)
#       a heading for each class day, with the assignments due for that
#       class and its video links
# Weeks with no class (spring break, finals) get no module.
#
# Run 06_course_pages.R and 07_assignments.R first: the modules point at
# their pages and assignments. The assignments are the ones listed in
# course_content/assignments.csv; each goes under the first class on or
# after its due date.
# Each week's module opens unlock_days_before days before its first class
# (settings.csv), so students see the course a week at a time.
#
# Rerun any time. Modules are matched by name ("Week 03", "Start here")
# and items by their page, link or assignment, so nothing is added twice.
# A class heading is matched by its date ("Tue Mar 16: ..."), so when a
# topic changes in the schedule the heading is renamed. Items you add by
# hand in Canvas (files, other links) are left alone.

source(here::here("R", "00_setup.R"))

# TRUE = report only; FALSE = actually create/update modules in Canvas
dry_run <- FALSE

unlock_days_before <- setting_number("unlock_days_before", "3")
unlock_time <- setting_time("unlock_time", "08:00")
publish_modules <- setting_yes("publish_modules", "yes")

# 1. The weeks ------------------------------------------------------------
plan <- read_course_plan()

# Talk days are named by their kind in talk_day_timing.csv
talk_days_df <- read_talk_days(plan$meetings)

classes_df <- plan$meetings %>%
  filter(!is.na(meeting)) %>%
  left_join(talk_days_df %>% select(meeting, day_label), by = "meeting") %>%
  mutate(
    student_topic = if_else(talk_day, day_label, topic),
    week_label = str_c("Week ", sprintf("%02d", week))
  )

weeks_df <- classes_df %>%
  group_by(week, week_label) %>%
  summarise(
    class_days = str_c(date_label(date), collapse = " and "),
    first_class = min(date),
    .groups = "drop"
  ) %>%
  mutate(
    module_name = str_c(week_label, ": ", class_days),
    match = str_c("^", week_label, "\\b"),
    unlock_at = to_canvas_time(ymd_hm(
      str_c(first_class - days(unlock_days_before), " ", unlock_time),
      tz = class_tz
    ))
  )

videos_df <- plan$videos %>%
  mutate(video = str_remove(video, ":\\s*(show|pick) .*$"))

pages_df <- get_pages()
page_url_for <- function(match) {
  hit <- pages_df %>% filter(str_detect(page_title, match))
  if (nrow(hit) == 0) NA_character_ else hit$page_url[1]
}

# The assignments in assignments.csv, as 07_assignments.R made them in
# Canvas. Each one with a due date is filed under the first class on or
# after that date (a slide due 8 pm Wednesday goes with Thursday's class).
assign_df <- read_assignments(plan)
canvas_df <- get_assignments()
check_unique_names(canvas_df, assign_df$name)
assignments_df <- assign_df %>%
  select(name, own_talk) %>%
  inner_join(
    canvas_df %>% select(assignment_id, name, due_at = due_at_old),
    by = "name"
  )
missing <- setdiff(assign_df$name, assignments_df$name)
if (length(missing) > 0) {
  message(
    "Not in Canvas yet (run 07_assignments.R first): ",
    str_c(missing, collapse = ", ")
  )
}

# "Your talk": the own-talk assignments, in the order of assignments.csv
your_talk_ids <- assignments_df %>%
  filter(own_talk) %>%
  pull(assignment_id)

class_dates <- sort(classes_df$date)
dated_assignments_df <- assignments_df %>%
  filter(!is.na(due_at), !own_talk) %>%
  mutate(
    due_local = with_tz(ymd_hms(due_at), class_tz),
    class_date = map_vec(
      as_date(due_local),
      \(d) {
        later <- class_dates[class_dates >= d]
        if (length(later) == 0) as_date(NA) else min(later)
      },
      .ptype = as_date(character())
    )
  ) %>%
  filter(!is.na(class_date)) %>%
  arrange(due_local)

# 2. Canvas helpers -------------------------------------------------------
get_modules <- function() {
  mods <- canvas_req() %>%
    req_url_path_append("courses", course_id, "modules") %>%
    canvas_get_all()
  tibble(
    module_id = map_chr(mods, \(m) as.character(m$id)),
    module_name = map_chr(mods, "name"),
    position = map_int(mods, "position"),
    unlock_at = map_chr(mods, \(m) m$unlock_at %||% NA_character_),
    published = map_lgl(mods, \(m) m$published %||% NA)
  )
}

get_items <- function(module_id) {
  if (is.na(module_id)) {
    return(tibble(
      item_id = character(),
      type = character(),
      title = character(),
      page_url = character(),
      external_url = character(),
      content_id = character()
    ))
  }
  items <- canvas_req() %>%
    req_url_path_append("courses", course_id, "modules", module_id, "items") %>%
    canvas_get_all()
  tibble(
    item_id = map_chr(items, \(i) as.character(i$id)),
    type = map_chr(items, "type"),
    title = map_chr(items, "title"),
    page_url = map_chr(items, \(i) i$page_url %||% NA_character_),
    external_url = map_chr(items, \(i) i$external_url %||% NA_character_),
    content_id = map_chr(items, \(i) as.character(i$content_id %||% NA))
  )
}

# Create the module, or bring an existing one's name, position, unlock date
# and published state up to date. Returns its id (NA for a new one in a
# dry run).
upsert_module <- function(name, match, position, unlock_at, modules_df) {
  hit <- modules_df %>% filter(str_detect(module_name, match))
  settings <- list(name = name, position = position)
  if (!is.na(unlock_at)) {
    settings$unlock_at <- unlock_at
  }

  if (nrow(hit) == 0) {
    res <- canvas_send(
      path_parts = list("courses", course_id, "modules"),
      body = list(module = settings),
      label = str_c("create module: ", name)
    )
    module_id <- if (is.null(res)) NA_character_ else as.character(res$id)
    if (publish_modules && !is.na(module_id)) {
      canvas_send(
        path_parts = list("courses", course_id, "modules", module_id),
        body = list(module = list(published = TRUE)),
        method = "PUT",
        label = str_c("publish module: ", name)
      )
    }
    return(module_id)
  }

  hit <- hit[1, ]
  changed <- hit$module_name != name ||
    hit$position != position ||
    !identical(hit$unlock_at, unlock_at) ||
    !identical(hit$published, publish_modules)
  if (changed) {
    canvas_send(
      path_parts = list("courses", course_id, "modules", hit$module_id),
      body = list(module = c(settings, list(published = publish_modules))),
      method = "PUT",
      label = str_c("update module: ", name)
    )
  }
  hit$module_id
}

# Add the items a module is missing. `wanted` has type, title, page_url,
# external_url, content_id; a Page is matched by page_url, an ExternalUrl
# by its link, an Assignment by its id, a class heading ("Tue Mar 16: ...")
# by its date and any other SubHeader by its title. A class heading whose
# topic has changed is renamed.
class_heading <- "^(Mon|Tue|Wed|Thu|Fri|Sat|Sun) [A-Z][a-z]{2} [0-9]{1,2}: "
add_missing_items <- function(module_id, module_name, wanted) {
  have <- get_items(module_id)
  key <- function(type, title, page_url, external_url, content_id) {
    case_when(
      type == "Page" ~ str_c("Page|", page_url),
      type == "ExternalUrl" ~ str_c("Url|", external_url),
      type == "Assignment" ~ str_c("Assignment|", content_id),
      type == "SubHeader" & str_detect(title, class_heading) ~
        str_c("Class|", str_extract(title, class_heading)),
      TRUE ~ str_c(type, "|", title)
    )
  }
  have_keys <- key(
    have$type,
    have$title,
    have$page_url,
    have$external_url,
    have$content_id
  )

  # Class headings already there under an older topic: rename them
  renames <- wanted %>%
    filter(type == "SubHeader") %>%
    mutate(key = key(type, title, page_url, external_url, content_id)) %>%
    inner_join(
      have %>%
        mutate(key = have_keys) %>%
        filter(type == "SubHeader") %>%
        select(key, item_id, old_title = title),
      by = "key"
    ) %>%
    filter(title != old_title)
  pwalk(renames %>% select(title, item_id, old_title), \(title, item_id, old_title) {
    canvas_send(
      path_parts = list("courses", course_id, "modules", module_id, "items", item_id),
      body = list(module_item = list(title = title)),
      method = "PUT",
      label = str_c("rename in ", module_name, ": ", old_title, " -> ", title)
    )
  })

  wanted %>%
    mutate(
      position = row_number(),
      key = key(type, title, page_url, external_url, content_id)
    ) %>%
    filter(!key %in% have_keys) %>%
    select(type, title, page_url, external_url, content_id, position) %>%
    pwalk(\(type, title, page_url, external_url, content_id, position) {
      item <- list(type = type, title = title, position = position)
      if (type == "Page") {
        item$page_url <- page_url
      }
      if (type == "Assignment") {
        item$content_id <- content_id
      }
      if (type == "ExternalUrl") {
        item$external_url <- external_url
        item$new_tab <- TRUE
      }
      if (is.na(module_id)) {
        message("[dry run] would add to ", module_name, ": ", type, " ", title)
        return(invisible(NULL))
      }
      res <- canvas_send(
        path_parts = list("courses", course_id, "modules", module_id, "items"),
        body = list(module_item = item),
        label = str_c("add to ", module_name, ": ", type, " ", title)
      )
      # Headings and links are created unpublished; pages and assignments
      # follow their own published setting
      if (
        !is.null(res) &&
          type %in% c("SubHeader", "ExternalUrl") &&
          publish_modules
      ) {
        canvas_send(
          path_parts = list(
            "courses",
            course_id,
            "modules",
            module_id,
            "items",
            res$id
          ),
          body = list(module_item = list(published = TRUE)),
          method = "PUT",
          label = str_c("publish item: ", title)
        )
      }
    })
}

item_row <- function(
  type,
  title,
  page_url = NA_character_,
  external_url = NA_character_,
  content_id = NA_character_
) {
  tibble(
    type = type,
    title = title,
    page_url = page_url,
    external_url = external_url,
    content_id = content_id
  )
}

# 3. Build the modules ----------------------------------------------------
modules_df <- get_modules()

# Start here
start_items <- bind_rows(
  item_row(
    "Page",
    "Build your talk",
    page_url = page_url_for("^Build your talk$")
  ),
  item_row(
    "Page",
    "Course schedule",
    page_url = page_url_for("^Course schedule$")
  ),
  item_row("Page", "Talks", page_url = page_url_for("^Talks$"))
) %>%
  filter(!is.na(page_url))

start_id <- upsert_module(
  "Start here",
  "^Start here$",
  1,
  NA_character_,
  modules_df
)
add_missing_items(start_id, "Start here", start_items)

# Your talk: the assignments whose due dates follow each student's talk
your_talk_items <- assignments_df %>%
  filter(assignment_id %in% your_talk_ids) %>%
  mutate(order = match(assignment_id, your_talk_ids)) %>%
  arrange(order) %>%
  with(item_row("Assignment", name, content_id = assignment_id))

talk_id <- upsert_module(
  "Your talk",
  "^Your talk$",
  2,
  NA_character_,
  modules_df
)
add_missing_items(talk_id, "Your talk", your_talk_items)

# One module per week
weeks_df %>%
  mutate(position = row_number() + 2L) %>%
  select(week, week_label, module_name, match, position, unlock_at) %>%
  pwalk(\(week, week_label, module_name, match, position, unlock_at) {
    week_page <- page_url_for(match)
    if (is.na(week_page)) {
      message(week_label, ": no page yet; run 06_course_pages.R first")
    }

    day_items <- classes_df %>%
      filter(week == !!week) %>%
      pmap(\(meeting, date, student_topic, ...) {
        vids <- videos_df %>% filter(meeting == !!meeting)
        due <- dated_assignments_df %>% filter(class_date == !!date)
        bind_rows(
          item_row("SubHeader", str_c(date_label(date), ": ", student_topic)),
          item_row("Assignment", due$name, content_id = due$assignment_id),
          item_row(
            "ExternalUrl",
            str_c("Video: ", vids$video),
            external_url = vids$link
          )
        )
      }) %>%
      list_rbind()

    wanted <- bind_rows(
      if (!is.na(week_page)) {
        item_row("Page", module_name, page_url = week_page)
      },
      day_items
    )

    module_id <- upsert_module(
      module_name,
      match,
      position,
      unlock_at,
      modules_df
    )
    add_missing_items(module_id, module_name, wanted)
  })

message(
  "Done. dry_run = ",
  dry_run,
  ". ",
  nrow(weeks_df),
  " weekly modules + Start here + Your talk."
)
