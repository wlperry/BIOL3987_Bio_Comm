# 02_sync_roster.R
# Pull the class roster from Canvas and set everything up from it:
#   1. a local folder per student:   student_talks/Last_First/
#   2. a row per student in          data/talk_schedule.csv
#   3. a Canvas Files folder each:   Student_Talks/Last_First (locked)
#
# Run at the start of term and again after adds/drops. It never
# overwrites what you've typed: existing CSV rows are kept as they are,
# and new students are added at the bottom with a blank date and title.
#
# Then fill in talk_date (YYYY-MM-DD) in data/talk_schedule.csv.
# talk_title is filled in from students' "Talk title" submissions by
# 03_talk_titles.R. To fix a title yourself, type it in title_override:
# that always wins over what the student submitted.

source(here::here("R", "00_setup.R"))

# TRUE  = local folders and CSV only, Canvas untouched
# FALSE = also create the Canvas folders
dry_run <- FALSE

students_df <- get_roster()

students_df %>% select(name, folder_name)

# 1. Local folders -------------------------------------------------------
dir.create(student_talks_dir, showWarnings = FALSE)

students_df$folder_name %>%
  walk(\(f) dir.create(file.path(student_talks_dir, f), showWarnings = FALSE))

# 2. Schedule CSV --------------------------------------------------------
dir.create(dirname(schedule_file), showWarnings = FALSE)

schedule_df <- if (file.exists(schedule_file)) {
  read_csv(schedule_file, col_types = cols(.default = col_character()))
} else {
  tibble(
    talk_date = character(),
    speaker = character(),
    folder_name = character(),
    talk_title = character(),
    title_override = character()
  )
}

if (!"title_override" %in% names(schedule_df)) {
  schedule_df <- schedule_df %>% mutate(title_override = NA_character_)
}

new_rows_df <- students_df %>%
  filter(!sortable_name %in% schedule_df$speaker) %>%
  transmute(
    talk_date = NA_character_,
    speaker = sortable_name,
    folder_name,
    talk_title = NA_character_,
    title_override = NA_character_
  )

schedule_df <- schedule_df %>%
  mutate(folder_name = make_folder_name(speaker)) %>%
  bind_rows(new_rows_df) %>%
  select(
    talk_date,
    speaker,
    folder_name,
    talk_title,
    title_override,
    everything()
  ) %>%
  arrange(talk_date, speaker)

write_csv(schedule_df, schedule_file, na = "")

message(nrow(new_rows_df), " new student(s) added to data/talk_schedule.csv")

# In the CSV but not on the roster (dropped the class, or a typo)?
schedule_df %>%
  filter(!speaker %in% students_df$sortable_name) %>%
  select(speaker)

# 3. Canvas folders ------------------------------------------------------
# The top folder starts LOCKED so students see nothing until you unlock
# it (end of 05_collect_materials.R, or in Canvas Files).
ensure_folder(talks_root, locked = TRUE)

students_df$folder_path %>%
  walk(ensure_folder)
