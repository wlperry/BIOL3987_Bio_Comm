# Course content

These files describe the course itself. The R scripts read them every time they run, so you can change the course here without reading or editing any R code. None of them hold student information, so they are safe to share and to commit.

The dates, topics, videos and "Items Due" for each class are in the master Excel schedule (`course_plan_file` in `settings.csv`). The files here add everything else.

| File | One row per | Used by |
|---|---|---|
| `settings.csv` | setting | every script |
| `assignments.csv` | Canvas assignment | `07_assignments.R`, `08_modules.R` (and `03`, `05` through the key column) |
| `roadmap.csv` | step on the Build your talk page | `06_course_pages.R` |
| `parts.csv` | part of the course (the schedule's Phase column) | `06`, `07`, `08`, `10` |
| `talk_day_timing.csv` | line of a talk-day plan ("How the class runs"), in a block per kind of talk day | `06_course_pages.R`, `08_modules.R` |
| `peer_forms.csv` | question on a paper peer-evaluation form | `10_peer_forms.R` |

After editing, rerun the script that uses the file. If something in a file can't be read, the script stops before changing anything and says where the problem is, for example `assignments.csv, row 6 (Lightning talk slide): meeting 31 isn't in the Excel schedule`. Row numbers are the ones Excel shows.

## Editing in Excel

- Save with **File > Save As > CSV UTF-8**. Plain "CSV" can garble accented letters and symbols.
- Keep the first row (the column names) as it is. Columns can be wide; wrap text if you like.
- Lists of meetings are numbers separated by spaces: `7 8 9 10 11 12`. Don't type `7-12`: Excel turns it into a date.
- Times can be `20:00` or `8:00 PM`; both work.

## settings.csv

`setting, value, notes`. Change the value; the notes are for people.

| setting | what it is |
|---|---|
| `course_id` | the number in the course's Canvas address |
| `course_plan_file` | the master Excel schedule, inside the project folder |
| `class_days` | shown on the Course schedule page ("Tuesdays and Thursdays") |
| `class_start`, `class_end` | class times; "start of class" due dates use `class_start` |
| `room`, `time_zone` | |
| `talks_root` | the top folder in Canvas Files for each student's talk materials |
| `announce_time` | talk announcements go out at this time the day before each talk day |
| `publish_assignments`, `publish_modules` | yes or no |
| `unlock_days_before`, `unlock_time` | each weekly module opens this long before its first class |
| `build_your_talk_intro_1`, `_2`, ... | the paragraphs at the top of the Build your talk page, in order |
| `form_header` | printed at the top of every peer-evaluation form, before the class it's used in ("BIOL 3987") |
| `peer_forms_page_intro` | the paragraph at the top of the Peer evaluation forms page in Canvas |

## assignments.csv

One row per Canvas assignment. `07_assignments.R` creates or updates them, matched by name, and `08_modules.R` files each one under its class.

| column | what to put in it |
|---|---|
| `group` | the Canvas assignment group ("Building the talk"); made if it doesn't exist |
| `name` | the assignment's name in Canvas. Renaming a row makes a new assignment, so rename it in Canvas too |
| `meetings` | the class it goes with (`6`), several (`13 14 15 16 18 19`: due at the last), `talk days`, or `own talk` (each student's due date follows their talk date) |
| `days_offset` | days before (negative) or after the class or talk: `-1` = the day before, `-7` = a week before, `7` = a week after. Blank = 0 |
| `due_time` | `start of class`, `end of class`, or a time like `20:00`. Blank = start of class |
| `hand_in` | `upload`, `text`, `link`, `paper` or `nothing`; two joined with "or" (`upload or text`) |
| `points` | a number, `2 per class` (2 times the number of meetings), or blank = not graded yet |
| `grading` | `complete/incomplete`, `points`, `percent`, `letter grade` or `ungraded` |
| `instructions` | what students see. `{dates}` becomes the list of class dates. Sent when the assignment is created; set `update_instructions <- TRUE` in `07_assignments.R` to replace the wording on existing ones |
| `key` | leave as it is: other scripts find these assignments by key (`title` holds the talk titles; `abstract`, `poster` and `slides` are collected by `05_collect_materials.R`; `talk`) |

The "Items Due" column of the Excel schedule says what is due "In Canvas" and what to "Bring to class"; keep it in step with this file.

## roadmap.csv

The steps on the Build your talk page: `step`, `meetings` (as above; `talk days` shows as a date range), `what_you_make`.

## parts.csv

One row per value in the Excel schedule's Phase column, spelled exactly the same. `heading` is the row shown on the Course schedule page where that part starts. `talk_days` = yes marks the part whose classes are talk days: they show their kind of day from `talk_day_timing.csv` and its plan, and `talk days` in the other files means these classes.

## talk_day_timing.csv

One block of rows per kind of talk day, each row a line of its "How the class runs" table.

| column | what to put in it |
|---|---|
| `day` | the kind of day, on every row of its block. Students see it as that class's topic ("Student talks", "Case study: paper, talk and review") |
| `meetings` | the talk days that use this block (`21 23 25 27`), on any one row of it. The block with `talk days` covers every talk day no other block names |
| `time`, `what` | one line of the plan, in order |

To change which days are case studies, change their meetings here and the Topic and In class cells in the Excel schedule. Every meeting must be a talk day, and no meeting can be in two blocks.

## peer_forms.csv

One row per question on a paper form. `10_peer_forms.R` makes one Word file and one PDF per form, named after it (`abstract_review.docx`, `abstract_review.pdf`), and puts the blank forms on Canvas. The layout is in `quarto_forms/peer_form.qmd`.

| column | what to put in it |
|---|---|
| `form` | the form's title, on every row of that form |
| `meetings` | the classes it's used in (`6 7`, `talk days`), on any one row of the form |
| `who` | who the form is about (Author, Speaker, Presenter), on any one row |
| `type` | `rate` (circled 1 = not yet, 2 = mostly, 3 = yes) or `write` (answered on a line) |
| `question` | the item or question, as printed |

Every form also gets "One thing that worked", "One thing to change first" and the reviewer's strip. The form whose meetings are `talk days` is printed for each talk day with the speakers' names and titles. Forms with more than about 7 lines get a full sheet instead of half.
