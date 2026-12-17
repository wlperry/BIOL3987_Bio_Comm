# 05_collect_materials.R
# Copy each student's submitted abstract, poster/flyer and slides
#   from Canvas assignments  ->  student_talks/Last_First/  (your Mac)
#                            ->  Canvas Files/Student_Talks/Last_First/
# Run whenever new submissions come in. Re-uploads replace old copies.
#
# Finds the three assignments by the abstract, poster and slides keys in
# course_content/assignments.csv (Final abstract, Final flyer, Final slides).

source(here::here("R", "00_setup.R"))

# TRUE  = download to your Mac only, nothing uploaded to Canvas
# FALSE = also upload into the students' Canvas folders
dry_run <- FALSE

students_df <- get_roster()

# 1. Find every submitted file -------------------------------------------
# Same columns even when nobody has submitted yet, so the joins below work
no_files <- tibble(
  user_id = integer(),
  file_name = character(),
  file_url = character()
)

get_submission_files <- function(assignment_id) {
  files <- canvas_req() %>%
    req_url_path_append(
      "courses",
      course_id,
      "assignments",
      assignment_id,
      "submissions"
    ) %>%
    canvas_get_all() %>%
    keep(\(s) length(s$attachments) > 0) %>%
    map(\(s) {
      tibble(
        user_id = s$user_id,
        file_name = map_chr(s$attachments, "display_name"),
        file_url = map_chr(s$attachments, "url")
      )
    }) %>%
    list_rbind()

  bind_rows(no_files, files)
}

assignment_ids <- get_assignment_ids(c("abstract", "poster", "slides"))

submissions_df <- assignment_ids %>%
  map(get_submission_files) %>%
  list_rbind(names_to = "item") %>%
  inner_join(students_df, by = "user_id") %>%
  mutate(
    # e.g. Perry_Bill_poster_myflyer.pdf, so items are easy to tell apart
    new_name = str_c(folder_name, "_", item, "_", file_name),
    local_path = file.path(student_talks_dir, folder_name, new_name)
  )

# Who has submitted what? One row per student, one column per item
status_df <- students_df %>%
  select(name, user_id) %>%
  cross_join(tibble(item = names(assignment_ids))) %>%
  left_join(
    submissions_df %>% distinct(user_id, item) %>% mutate(done = TRUE),
    by = c("user_id", "item")
  ) %>%
  mutate(
    item = factor(item, levels = names(assignment_ids)),
    status = if_else(is.na(done), "not submitted yet", "submitted")
  ) %>%
  select(name, item, status) %>%
  pivot_wider(names_from = item, values_from = status)

message(
  nrow(distinct(submissions_df, user_id, item)), " of ",
  nrow(students_df) * length(assignment_ids), " items submitted"
)
print(status_df, n = Inf)

# 2. Download to your Mac ------------------------------------------------
submissions_df %>%
  select(file_url, local_path) %>%
  pwalk(\(file_url, local_path) {
    dir.create(dirname(local_path), recursive = TRUE, showWarnings = FALSE)
    canvas_url_req(file_url) %>% req_perform(path = local_path)
  })

# 3. Upload into each student's Canvas folder -----------------------------
submissions_df %>%
  select(local_path, folder_path) %>%
  pwalk(upload_to_canvas)

# 4. Unlock the folders for the class (run once, when ready) --------------
# root_folder <- canvas_req() %>%
#   req_url_path_append("courses", course_id, "folders", "by_path", talks_root) %>%
#   req_perform() %>%
#   resp_body_json() %>%
#   last()
#
# canvas_req() %>%
#   req_url_path_append("folders", root_folder$id) %>%
#   req_method("PUT") %>%
#   req_body_json(list(locked = FALSE)) %>%
#   req_perform()
