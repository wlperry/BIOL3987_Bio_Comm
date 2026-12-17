# BIOL 3987 Bio Comm: Canvas site from R

Scripts that build and update the BIOL 3987 Canvas site from R/Positron. The course itself (Canvas course ID, class times, assignments, the Build your talk steps, the peer forms) is described in plain CSV files in `course_content/`, so it can be changed in Excel without reading R code.

## Layout

```         
course_content/         what the course is: settings, assignments, forms (see its README)
  settings.csv  assignments.csv  roadmap.csv  parts.csv
  talk_day_timing.csv  peer_forms.csv
R/
  00_setup.R             reads course_content/ + shared helpers
  01_welcome_page.R      pages/welcome.qmd -> Canvas front page
  02_sync_roster.R       roster -> student folders + rows in the schedule CSV
  03_talk_titles.R       "Talk title" assignment -> newest titles into the CSV
  04_talk_schedule.R     schedule CSV -> calendar, Q&A discussions, announcements, Talks page
  05_collect_materials.R submissions -> student_talks/ and Canvas Student_Talks/ folders
  06_course_pages.R      course plan -> weekly pages, Course schedule, Build your talk
  07_assignments.R       course plan + talk dates -> assignments and each speaker's due dates
  08_modules.R           course plan -> Start here, Your talk, one module per week
  10_peer_forms.R        paper peer-evaluation forms (Word + PDF) -> Canvas folders + download page
pages/
  welcome.qmd
quarto_forms/
  peer_form.qmd          the layout of the peer forms (10_peer_forms.R fills it in)
  peer_form_style.docx   the Word styles for the forms
data/            (git-ignored) talk_schedule.csv
student_talks/   (git-ignored) Last_First/ folder per student with their files
output/          (git-ignored) previews, rendered fragments, peer_forms_word/ and peer_forms_pdf/
_instructor_notes_videos/  (git-ignored) course plan spreadsheet, instructor notes, videos
```

`data/`, `student_talks/` and `output/` contain student names and work. They are git-ignored and must never be committed: this repo is public. `_instructor_notes_videos/` holds instructor-only material and is git-ignored too.

## The course plan

`_instructor_notes_videos/2027_sp_bio_comm_schedule_v2.xlsx` is the master schedule, kept in Excel so colleagues can edit it without R (path: `course_plan_file` in `course_content/settings.csv`). The scripts read two sheets:

- **Schedule**: one row per class day: date, topic, items due, meeting number, phase, what happens in class, peer feedback, what to prepare. Spring break and finals rows have no meeting number.
- **Videos**: one row per video shown in class, with its link and what to watch for.

The Talk Days and Due Dates sheets are for you; no script reads them.

## Course content

Everything else the scripts put in Canvas comes from the CSV files in `course_content/`. `course_content/README.md` explains every file and column.

- `settings.csv`: course ID, class days and times, room, module opening times, the Build your talk intro
- `assignments.csv`: every assignment: group, class, due date and time, how it's handed in, points, instructions
- `roadmap.csv`: the steps on the Build your talk page
- `parts.csv`: the parts of the course (the schedule's Phase column), their headings, and which part is talk days
- `talk_day_timing.csv`: each kind of talk day (two talks, case study, last day): its name and its "How the class runs" plan
- `peer_forms.csv`: every question on the paper peer-evaluation forms

Edit them in Excel and save as "CSV UTF-8". If a file has a problem, the script stops before changing anything and names the file, the row and what's wrong.

## The schedule CSV

| column           | who fills it in                                          |
|------------------|------------------------------------------------------|
| `talk_date`      | you (YYYY-MM-DD)                                         |
| `speaker`        | 02_sync_roster.R ("Last, First" from Canvas); don't edit |
| `folder_name`    | 02_sync_roster.R; don't edit                             |
| `talk_title`     | 03_talk_titles.R, from the student's newest submission   |
| `title_override` | you, only to replace a student's title; always wins      |

## Setup (once)

1.  `~/.Renviron` has `CANVAS_API_KEY=...` and `CANVAS_BASE_URL=https://canvas.umn.edu`
2.  Packages: `install.packages(c("tidyverse", "httr2", "here", "xml2", "quarto", "readxl"))`
3.  Check `course_content/settings.csv`: course ID, class days and times, room

## Before term: course pages, assignments and modules

1.  **`06_course_pages.R`**: one page per week ("Week 03: Tue Jan 26 and Thu Jan 28"), a Course schedule page and a Build your talk page. Each class shows the spreadsheet's Items Due, which says what goes "In Canvas" and what to "Bring to class"; keep that column in step with `course_content/assignments.csv`. Previews go to `output/course_pages/`; open them before setting `dry_run <- FALSE`.
2.  **`07_assignments.R`**: the 14 assignments in `course_content/assignments.csv`, in three groups. Students hand in on Canvas only what you read or the scripts need; everything else used in class is brought to class.
    - **Building the talk**: Top 3 topics, Talk title (ungraded; `03_talk_titles.R` reads it), Abstract draft, Talk outline (with core papers and take-home message), Lightning talk slide, Lightning talk slide 2, Full slide deck draft. Complete/incomplete, due at the start of class.
    - **Peer feedback**: one per part of the course (building the pieces, draft and rehearse, talk days), with no submission. Keep the cut-off reviewer strips of the paper forms in an envelope per student and enter the total at the end of each part: check plus = 2, check = 1, 0 for each class with a form.
    - **Your talk**: Final abstract, Final flyer and Final slides (20 points each), and Talk, each due relative to the student's own talk date. Case-study speakers upload their main paper with the final abstract.

    Points and grading are in the CSV; a blank points cell is created ungraded until you decide. Instructions are written only when an assignment is created, so edits you make in Canvas stay; set `update_instructions <- TRUE` in the script once to replace them with the CSV's wording. A row you delete is left alone in Canvas; delete it there. If Canvas has two assignments with the same name, the script stops before changing anything.
3.  **`08_modules.R`**: Start here, Your talk, then one module per week with its page, and for each class day its heading, the assignments due that day and the video links. A heading is matched by its date, so when a topic changes the heading is renamed. Each week opens 3 days before its first class (`unlock_days_before` in `settings.csv`). The assignments are the ones in `assignments.csv`.

Rerun all three after you change the spreadsheet or the CSV files. Pages, assignments and modules are matched by name ("Week 03", "Abstract draft"), so reruns update them instead of duplicating them. Grades are never touched, and items you add to a module by hand are left alone.

## Paper peer-evaluation forms

**`10_peer_forms.R`** makes every form as a Word file and a PDF, in `output/peer_forms_word/` and `output/peer_forms_pdf/`: one file per form, named after it (`abstract_review.docx`; two forms per sheet, or a full sheet for long forms), plus `all_peer_forms`. Once talk dates are in the talk schedule CSV, it also makes `talk_day_YYYY-MM-DD` with each speaker's name and title printed on enough forms for the class. Both folders are emptied and remade on every run, so deleting `output/` loses nothing.

Then it uploads the blank forms to two Canvas Files folders with the same names, `peer_forms_word` and `peer_forms_pdf`, and creates or updates the page **Peer evaluation forms**, which lists each form, when it's used and links to both files. The talk-day forms have student names on them and are never uploaded. A colleague without a Canvas token still gets the files; the upload is skipped.

- The questions are in `course_content/peer_forms.csv`; the line at the top of each form (`form_header`) and the page's opening paragraph (`peer_forms_page_intro`) are in `settings.csv`.
- The layout is `quarto_forms/peer_form.qmd`: plain markdown with a little R. Click Render in Positron to see a sample form. For the Word files, open `quarto_forms/peer_form_style.docx` in Word and change its styles (fonts, sizes, line spacing); the PDF settings are in the `{=typst}` block at the top of the .qmd.

Each form ends with the reviewer's strip, between dashed lines: the reviewer's name and a grade (check plus, check, 0). Grade the reviewer, cut the strip off and keep it, and hand the rest back to the author or speaker.

## Start of term

1.  **`02_sync_roster.R`**: a folder per student and a row per student in the CSV. Rerun after adds/drops; it never overwrites what you've typed.
2.  **`03_talk_titles.R`** with `dry_run <- FALSE` once: creates the ungraded "Talk title" assignment. Students type their title and can resubmit whenever it changes.
3.  **Fill in `talk_date`** in `data/talk_schedule.csv`.

## During the term (rerun as often as you like)

1.  **`03_talk_titles.R`**: pulls the newest titles into the CSV and lists what changed.
2.  **`04_talk_schedule.R`**: creates or updates the calendar events, Q&A discussions, scheduled announcements and Talks page. Changed titles and dates update the existing items, matched by speaker name.
3.  **`05_collect_materials.R`**: copies new submissions into each student's folder here and in Canvas. Unlock the Canvas folders (step 4 in that script) when you want the class to see them.
4.  **`01_welcome_page.R`**: whenever you edit `pages/welcome.qmd`.
5.  **`06_course_pages.R`**: after talk dates are in the CSV, to list each day's speakers on the weekly pages.
6.  **`07_assignments.R`**: after talk dates are in the CSV or change. Each speaker gets their own due dates: final abstract and flyer 7 days before the talk, final slides 8 pm the night before, and the talk on the day. Canvas shows each student only their own dates.
7.  **`10_peer_forms.R`**: after talk dates are in the CSV, for the named talk-day forms, and after any change to the forms.

Every script that changes Canvas has a `dry_run` switch at the top. `TRUE` only prints what it would do; `FALSE` makes the changes.