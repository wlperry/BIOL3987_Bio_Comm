# BIOL 3987 Bio Comm: Canvas site from R

Scripts that build and update the BIOL 3987 Canvas site
(canvas.umn.edu/courses/506222) from R/Positron.

## Layout

```
R/
  00_setup.R             settings (course ID, times, room, assignment IDs) + helpers
  01_welcome_page.R      pages/welcome.qmd -> Canvas front page
  02_sync_roster.R       roster -> student folders + rows in the schedule CSV
  03_talk_titles.R       "Talk title" assignment -> newest titles into the CSV
  04_talk_schedule.R     schedule CSV -> calendar, Q&A discussions, announcements, Talks page
  05_collect_materials.R submissions -> student_talks/ and Canvas Student_Talks/ folders
pages/
  welcome.qmd
data/            (git-ignored) talk_schedule.csv
student_talks/   (git-ignored) Last_First/ folder per student with their files
output/          (git-ignored) previews and rendered fragments
```

`data/`, `student_talks/` and `output/` contain student names and work.
They are git-ignored and must never be committed: this repo is public.

## The schedule CSV

| column           | who fills it in                                          |
|------------------|----------------------------------------------------------|
| `talk_date`      | you (YYYY-MM-DD)                                         |
| `speaker`        | 02_sync_roster.R ("Last, First" from Canvas); don't edit |
| `folder_name`    | 02_sync_roster.R; don't edit                             |
| `talk_title`     | 03_talk_titles.R, from the student's newest submission   |
| `title_override` | you, only to replace a student's title; always wins      |

## Setup (once)

1. `~/.Renviron` has `CANVAS_API_KEY=...` and `CANVAS_BASE_URL=https://canvas.umn.edu`
2. Packages: `install.packages(c("tidyverse", "httr2", "here", "xml2", "quarto"))`
3. Check `room` and, once the material assignments exist, `assignment_ids`
   in `R/00_setup.R`

## Start of term

1. **`02_sync_roster.R`**: a folder per student and a row per student in
   the CSV. Rerun after adds/drops; it never overwrites what you've typed.
2. **`03_talk_titles.R`** with `dry_run <- FALSE` once: creates the
   ungraded "Talk title" assignment. Students type their title and can
   resubmit whenever it changes.
3. **Fill in `talk_date`** in `data/talk_schedule.csv`.

## During the term (rerun as often as you like)

1. **`03_talk_titles.R`**: pulls the newest titles into the CSV and lists
   what changed.
2. **`04_talk_schedule.R`**: creates or updates the calendar events, Q&A
   discussions, scheduled announcements and Talks page. Changed titles and
   dates update the existing items, matched by speaker name.
3. **`05_collect_materials.R`**: copies new submissions into each student's
   folder here and in Canvas. Unlock the Canvas folders (step 4 in that
   script) when you want the class to see them.
4. **`01_welcome_page.R`**: whenever you edit `pages/welcome.qmd`.

Every script that changes Canvas starts with `dry_run <- TRUE`, which
only prints what it would do. Set it to `FALSE` to make the changes.
