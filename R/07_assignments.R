# 07_assignments.R
# Creates or updates the course's Canvas assignments from
# course_content/assignments.csv: one row per assignment, with its group,
# the class it goes with, when it's due, how it's handed in, its points and
# the instructions students see. Edit that file, not this script.
#
# Students hand in on Canvas only what you will read or the scripts need;
# everything else is brought to class (the weekly pages say which is which).
#   - Dated assignments are due at the class in their meetings column (the
#     last one, if several), moved by days_offset and due_time.
#   - "own talk" assignments get one due date per talk day ("Talk Tue Mar
#     30"), from each speaker's talk_date in data/talk_schedule.csv, moved
#     by days_offset (-7 = a week before the talk, 7 = a week after).
#   - Peer feedback: one "on paper" assignment per part of the course. Keep
#     the cut-off reviewer strips of the paper forms in an envelope per
#     student and enter the total at the end of each part.
#
# Rerun after changing assignments.csv, the Excel schedule or the talk
# dates. Assignments are matched by name, so nothing is duplicated, and
# grades are never touched. If Canvas has two assignments with the same
# name, the script stops before changing anything.
#   - Renaming a row makes a new assignment: rename it in Canvas too.
#   - A row you delete is left alone in Canvas: delete it there.
#   - Instructions are sent only when an assignment is created, so wording
#     you change in Canvas stays. Set update_instructions to TRUE once to
#     replace the Canvas wording with the file's.
# Then rerun 08_modules.R to put the assignments into their weeks.

source(here::here("R", "00_setup.R"))

# TRUE = report only; FALSE = actually create/update assignments in Canvas
dry_run <- FALSE

# TRUE = also replace each existing assignment's instructions in Canvas
# with the instructions in assignments.csv (only where they differ)
update_instructions <- FALSE

publish_assignments <- setting_yes("publish_assignments", "yes")

# 1. The assignments, from course_content/assignments.csv -----------------
plan <- read_course_plan()
assign_df <- read_assignments(plan)

# "<p>...</p>" per line of the instructions cell
instructions_html <- function(text) {
  paras <- str_split_1(coalesce(text, ""), "\\s*\\n\\s*")
  paras <- paras[nzchar(paras)]
  if (length(paras) == 0) {
    return("")
  }
  str_c("<p>", html_escape(paras), "</p>", collapse = "")
}

# Canvas wraps descriptions in its own style and script tags; compare the
# text inside them
clean_description <- function(x) {
  coalesce(x, "") %>%
    str_remove_all("<link[^>]*>") %>%
    str_remove_all("(?s)<script[^>]*>.*?</script>") %>%
    str_trim()
}

# 2. Assignment groups ----------------------------------------------------
# Find or create each group in the group column; returns name -> id
ensure_groups <- function(group_names) {
  g <- canvas_req() %>%
    req_url_path_append("courses", course_id, "assignment_groups") %>%
    canvas_get_all()
  have <- set_names(
    map_chr(g, \(x) as.character(x$id)),
    map_chr(g, "name")
  )
  ids <- map_chr(group_names, \(group_name) {
    if (group_name %in% names(have)) {
      return(unname(have[group_name]))
    }
    res <- canvas_send(
      path_parts = list("courses", course_id, "assignment_groups"),
      body = list(name = group_name),
      label = str_c("create assignment group: ", group_name)
    )
    if (is.null(res)) NA_character_ else as.character(res$id)
  })
  set_names(ids, group_names)
}

# 3. Create or update the assignments ------------------------------------
check_unique_names(get_assignments(), assign_df$name)
group_ids <- ensure_groups(unique(assign_df$group))

plan_df <- assign_df %>%
  mutate(
    group_id = unname(group_ids[group]),
    description = map_chr(instructions, instructions_html)
  ) %>%
  left_join(get_assignments(), by = "name")

plan_df %>%
  select(
    name,
    description,
    submission_types,
    points_possible,
    grading_type,
    due_at,
    group_id,
    assignment_id,
    due_at_old,
    points_old,
    grading_old,
    group_old,
    description_old
  ) %>%
  pwalk(\(
    name,
    description,
    submission_types,
    points_possible,
    grading_type,
    due_at,
    group_id,
    assignment_id,
    due_at_old,
    points_old,
    grading_old,
    group_old,
    description_old
  ) {
    settings <- list(
      name = name,
      submission_types = as.list(submission_types),
      points_possible = points_possible,
      grading_type = grading_type,
      published = publish_assignments
    )
    if (!is.na(due_at)) {
      settings$due_at <- due_at
    }
    if (!is.na(group_id)) {
      settings$assignment_group_id <- group_id
    }

    if (is.na(assignment_id)) {
      if (nzchar(description)) {
        settings$description <- description
      }
      canvas_send(
        path_parts = list("courses", course_id, "assignments"),
        body = list(assignment = settings),
        label = str_c(
          "create assignment: ",
          name,
          if (!is.na(due_at)) str_c(" (due ", due_at, ")") else ""
        )
      )
      return(invisible(NULL))
    }

    new_wording <- update_instructions &&
      nzchar(description) &&
      clean_description(description_old) != description
    if (new_wording) {
      settings$description <- description
    }

    changed <- !identical(coalesce(due_at, ""), coalesce(due_at_old, "")) ||
      !isTRUE(all.equal(points_possible, points_old)) ||
      !identical(grading_type, grading_old) ||
      (!is.na(group_id) && !identical(group_id, group_old)) ||
      new_wording
    if (changed) {
      canvas_send(
        path_parts = list("courses", course_id, "assignments", assignment_id),
        body = list(assignment = settings),
        method = "PUT",
        label = str_c(
          "update assignment: ",
          name,
          if (new_wording) " (new instructions)" else ""
        )
      )
    }
  })

# 4. Each speaker's due dates ---------------------------------------------
# One override per talk day ("Talk Tue Mar 30"), holding that day's speakers
talk_csv <- read_csv(
  schedule_file,
  col_types = cols(.default = col_character())
)
students_df <- get_roster()

speakers_df <- talk_csv %>%
  filter(!is.na(talk_date)) %>%
  mutate(talk_date = ymd(talk_date)) %>%
  left_join(
    students_df %>% select(sortable_name, user_id),
    by = c("speaker" = "sortable_name")
  )

unmatched <- speakers_df %>% filter(is.na(user_id))
if (nrow(unmatched) > 0) {
  message(
    "Not on the Canvas roster, so no due dates: ",
    str_c(unmatched$speaker, collapse = "; ")
  )
}
speakers_df <- speakers_df %>% filter(!is.na(user_id))

if (nrow(speakers_df) == 0) {
  message(
    "No talk dates in ",
    schedule_file,
    " yet: per-speaker due dates skipped"
  )
}

due_on <- function(date, time) {
  to_canvas_time(ymd_hm(str_c(date, " ", time), tz = class_tz))
}

wanted_overrides <- speakers_df %>%
  group_by(talk_date) %>%
  summarise(student_ids = list(sort(user_id)), .groups = "drop") %>%
  mutate(title = str_c("Talk ", date_label(talk_date)))

# The "own talk" rows of assignments.csv, with their Canvas ids
current_df <- get_assignments()
override_rules <- assign_df %>%
  filter(own_talk) %>%
  transmute(
    assignment = name,
    days_from_talk = days_offset,
    time = due_time,
    assignment_id = current_df$assignment_id[match(name, current_df$name)]
  )

get_overrides <- function(assignment_id) {
  o <- canvas_req() %>%
    req_url_path_append(
      "courses",
      course_id,
      "assignments",
      assignment_id,
      "overrides"
    ) %>%
    canvas_get_all()
  tibble(
    override_id = map_chr(o, \(x) as.character(x$id)),
    title = map_chr(o, \(x) x$title %||% NA_character_),
    student_ids_old = map(o, \(x) sort(as.character(unlist(x$student_ids)))),
    due_at_old = map_chr(o, \(x) x$due_at %||% NA_character_)
  )
}

if (nrow(wanted_overrides) > 0) {
  override_rules %>%
    pwalk(\(assignment, days_from_talk, time, assignment_id) {
      wanted <- wanted_overrides %>%
        mutate(due_at = due_on(talk_date + days(days_from_talk), time))

      if (is.na(assignment_id)) {
        message(
          "[dry run] '",
          assignment,
          "' doesn't exist yet; would set ",
          nrow(wanted),
          " talk-day due dates once it does"
        )
        return(invisible(NULL))
      }

      have <- get_overrides(assignment_id)
      both <- wanted %>% left_join(have, by = "title")

      # New talk days, and talk days whose speakers or date changed
      both %>%
        select(
          title,
          student_ids,
          due_at,
          override_id,
          student_ids_old,
          due_at_old
        ) %>%
        pwalk(\(
          title,
          student_ids,
          due_at,
          override_id,
          student_ids_old,
          due_at_old
        ) {
          body <- list(
            assignment_override = list(
              title = title,
              student_ids = as.list(student_ids),
              due_at = due_at
            )
          )
          if (is.na(override_id)) {
            canvas_send(
              path_parts = list(
                "courses",
                course_id,
                "assignments",
                assignment_id,
                "overrides"
              ),
              body = body,
              label = str_c(assignment, ": due ", due_at, " for ", title)
            )
          } else if (
            !identical(sort(as.character(student_ids)), student_ids_old) ||
              !identical(due_at, due_at_old)
          ) {
            canvas_send(
              path_parts = list(
                "courses",
                course_id,
                "assignments",
                assignment_id,
                "overrides",
                override_id
              ),
              body = body,
              method = "PUT",
              label = str_c(assignment, ": update ", title)
            )
          }
        })

      # Talk days nobody speaks on any more
      have %>%
        filter(str_detect(title, "^Talk "), !title %in% wanted$title) %>%
        pull(override_id) %>%
        walk(\(override_id) {
          canvas_send(
            path_parts = list(
              "courses",
              course_id,
              "assignments",
              assignment_id,
              "overrides",
              override_id
            ),
            body = list(),
            method = "DELETE",
            label = str_c(assignment, ": remove an old talk-day due date")
          )
        })
    })
}

not_graded <- assign_df %>% filter(not_graded_yet) %>% pull(name)
if (length(not_graded) > 0) {
  message(
    "Not graded yet (fill in their points in assignments.csv when you decide): ",
    str_c(not_graded, collapse = ", ")
  )
}
message("Done. dry_run = ", dry_run, ". ", nrow(assign_df), " assignments.")
