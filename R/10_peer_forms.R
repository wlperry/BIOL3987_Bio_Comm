# 10_peer_forms.R
# Paper peer-evaluation forms, as Word files and PDFs, put on Canvas with a
# page to download them from.
#
# Makes, from course_content/peer_forms.csv (the questions) and
# quarto_forms/peer_form.qmd (the layout):
#   output/peer_forms_word/  one Word file per form (idea_pitch.docx, ...),
#                            plus all_peer_forms.docx with every form
#   output/peer_forms_pdf/   the same, as PDFs
#   talk_day_YYYY-MM-DD.docx and .pdf in both folders, once talk dates are
#     in data/talk_schedule.csv: the talk-day form with each speaker's name
#     and title printed on it, one per audience member. These have student
#     names on them, so they are never uploaded.
# Both folders are emptied and remade every run.
#
# Every form has the same layout: the author or speaker at the top, items
# rated 1 = not yet, 2 = mostly, 3 = yes, then "one thing that worked" and
# "one thing to change first". Short forms print two to a sheet (cut it in
# half); long ones get a whole sheet. The reviewer writes their name on the
# strip at the bottom. You grade the reviewer there (check plus, check, 0),
# cut the strip off to keep, and hand the rest back to the author.
#
# Then, in Canvas:
#   - the blank forms go into two folders in Files, named like the output
#     folders: peer_forms_word and peer_forms_pdf
#   - the page "Peer evaluation forms" lists each form, when it's used,
#     and a link to each file
# With dry_run TRUE, or no Canvas token (a colleague without Canvas
# access), it only makes the files.
#
# To change a question, edit course_content/peer_forms.csv. To change the
# look, edit quarto_forms/peer_form.qmd, or for the Word files open
# quarto_forms/peer_form_style.docx in Word and change its styles.

source(here::here("R", "00_setup.R"))

# TRUE = make the files only; FALSE = also upload them and update the page
dry_run <- FALSE

word_dir <- file.path(output_dir, "peer_forms_word")
pdf_dir <- file.path(output_dir, "peer_forms_pdf")
template_dir <- here("quarto_forms")
page_title <- "Peer evaluation forms"
form_header <- setting("form_header", "BIOL 3987")

# 1. The forms, from course_content/peer_forms.csv -------------------------
# One row per question:
#   form      the form's title, on every row of the form
#   meetings  the classes it's used in ("6 7", "talk days"), on any one row
#   who       who it's about (Author, Speaker, ...), on any one row
#   type      rate (rated 1-3) or write (answered on lines)
#   question
# Forms with more than about 7 rows get a full sheet instead of half.
meetings_df <- read_course_plan()$meetings %>% filter(!is.na(meeting))

q <- read_content(
  "peer_forms.csv",
  c("form", "meetings", "who", "type", "question")
)
q$type <- str_to_lower(q$type)
for (i in seq_len(nrow(q))) {
  if (is.na(q$form[i])) {
    content_stop("peer_forms.csv", q$row[i], "form is blank")
  }
  if (!coalesce(q$type[i], "") %in% c("rate", "write")) {
    content_stop(
      "peer_forms.csv",
      q$row[i],
      "type should be rate or write",
      q$form[i]
    )
  }
  if (is.na(q$question[i])) {
    content_stop("peer_forms.csv", q$row[i], "question is blank", q$form[i])
  }
}

# "Q&A drill" -> "q_and_a_drill"
form_file_name <- function(title) {
  title %>%
    str_replace_all("&", " and ") %>%
    slugify() %>%
    str_replace_all("-", "_")
}

forms <- lapply(unique(q$form), \(f) {
  rows <- q %>% filter(form == f)
  one_value <- function(col) {
    v <- unique(na.omit(rows[[col]]))
    if (length(v) == 0) {
      content_stop(
        "peer_forms.csv",
        rows$row[1],
        str_c(col, " is blank on every row of this form"),
        f
      )
    }
    if (length(v) > 1) {
      content_stop(
        "peer_forms.csv",
        rows$row[1],
        str_c(
          "two different ",
          col,
          ": ",
          str_c(v, collapse = " and ")
        ),
        f
      )
    }
    v
  }
  meetings_cell <- one_value("meetings")
  tibble(
    id = form_file_name(f),
    title = f,
    meetings = list(parse_meetings(
      meetings_cell,
      meetings_df,
      "peer_forms.csv",
      rows$row[1],
      f
    )),
    talk_days = str_to_lower(str_squish(meetings_cell)) == "talk days",
    who = one_value("who"),
    rate = list(rows$question[rows$type == "rate"]),
    write = list(rows$question[rows$type == "write"])
  )
}) %>%
  list_rbind()

# 2. When each form is used, from the course plan ------------------------

when_label <- function(meetings, talk_days) {
  if (talk_days) {
    return("Talk days")
  }
  d <- meetings_df %>% filter(meeting %in% meetings) %>% arrange(date)
  n <- nrow(d)
  nums <- if (n == 1) {
    str_c("Meeting ", d$meeting)
  } else {
    str_c("Meetings ", str_c(d$meeting[-n], collapse = ", "), " & ", d$meeting[n])
  }
  # More than two dates: leave out the weekdays so the header fits
  dates <- if (n > 2) str_c(format(d$date, "%b "), day(d$date)) else date_label(d$date)
  str_c(nums, " | ", str_c(dates, collapse = ", "))
}

forms <- forms %>%
  mutate(
    when = map2_chr(meetings, talk_days, when_label),
    full_page = map2_lgl(rate, write, \(r, w) length(r) + 2 * length(w) > 7)
  )

# 3. Render with Quarto ---------------------------------------------------
find_quarto <- function() {
  found <- tryCatch(quarto::quarto_path(), error = \(e) "")
  candidates <- c(
    found %||% "",
    Sys.getenv("QUARTO_PATH"),
    unname(Sys.which("quarto")),
    "/Applications/Positron.app/Contents/Resources/app/quarto/bin/quarto",
    "/Applications/RStudio.app/Contents/Resources/app/quarto/bin/quarto",
    "/Applications/quarto/bin/quarto"
  )
  hit <- candidates[nzchar(candidates) & file.exists(candidates)]
  if (length(hit) == 0) {
    stop("Can't find Quarto. Install it from https://quarto.org")
  }
  hit[1]
}
quarto_bin <- find_quarto()

# Quarto renders in a scratch folder, so quarto_forms/ only ever holds the
# template
build_dir <- file.path(tempdir(), "peer_forms_build")
unlink(build_dir, recursive = TRUE)
dir.create(build_dir)
file.copy(file.path(template_dir, "peer_form_style.docx"), build_dir)

for (d in c(word_dir, pdf_dir)) {
  unlink(d, recursive = TRUE)
  dir.create(d, recursive = TRUE)
}

# One form, as the template's params$forms expects it. copies = 2 fills a
# sheet with a half-page form.
form_param <- function(f, name = "", copies = if (f$full_page) 1 else 2) {
  list(
    title = f$title,
    when = f$when,
    who = f$who,
    name = name,
    rate = f$rate[[1]],
    write = f$write[[1]],
    full_page = f$full_page,
    copies = copies
  )
}

# Render a list of forms into <name>.docx and <name>.pdf
render_forms <- function(form_list, name) {
  qmd <- file.path(build_dir, str_c(name, ".qmd"))
  params_file <- file.path(build_dir, str_c(name, "_params.json"))
  file.copy(file.path(template_dir, "peer_form.qmd"), qmd, overwrite = TRUE)
  jsonlite::write_json(
    list(header = form_header, forms = form_list),
    params_file,
    auto_unbox = TRUE
  )
  out <- system2(
    quarto_bin,
    c(
      "render", shQuote(qmd),
      "--to", "all",
      "--execute-params", shQuote(params_file),
      "--quiet"
    ),
    stdout = TRUE,
    stderr = TRUE
  )
  made <- file.path(build_dir, str_c(name, c(".docx", ".pdf")))
  if (!all(file.exists(made)) || !is.null(attr(out, "status"))) {
    stop("Quarto could not make ", name, ":\n", str_c(out, collapse = "\n"))
  }
  file.copy(made, file.path(c(word_dir, pdf_dir), basename(made)), overwrite = TRUE)
  unlink(made)
  message("Made ", name, ".docx and .pdf")
}

# 4. Blank forms ----------------------------------------------------------
form_rows <- split(forms, seq_len(nrow(forms)))
walk(form_rows, \(f) render_forms(list(form_param(f)), f$id))

# Every blank form, one sheet each
render_forms(map(form_rows, form_param) %>% unname(), "all_peer_forms")

# 5. Talk days: evaluation forms with the speaker's name and title -------
talk_form <- forms %>% filter(talk_days) %>% slice_head(n = 1)
if (sum(forms$talk_days) > 1) {
  message(
    "More than one form is for talk days; ",
    talk_form$title,
    " gets the speakers' names"
  )
}

if (nrow(talk_form) == 0) {
  message(
    "No form in peer_forms.csv has meetings = talk days: talk-day forms skipped"
  )
} else if (file.exists(schedule_file)) {
  talk_csv <- read_csv(
    schedule_file,
    col_types = cols(.default = col_character())
  )
  if (!"title_override" %in% names(talk_csv)) {
    talk_csv$title_override <- NA_character_
  }
  class_size <- nrow(talk_csv)

  talks_df <- talk_csv %>%
    filter(!is.na(talk_date)) %>%
    transmute(
      talk_date = ymd(talk_date),
      speaker = str_replace(speaker, "^(.*), (.*)$", "\\2 \\1"),
      title = coalesce(title_override, talk_title)
    ) %>%
    arrange(talk_date)

  if (nrow(talks_df) == 0) {
    message("No talk dates in ", schedule_file, " yet: talk-day forms skipped")
  }

  # One form per audience member (everyone but the speaker), rounded up to
  # fill the last sheet
  copies <- max(class_size - 1, 1)
  copies <- copies + copies %% 2

  talks_df %>%
    split(.$talk_date) %>%
    walk(\(day) {
      talk_date <- day$talk_date[1]
      f <- talk_form %>%
        mutate(when = str_c("Talk day | ", date_label(talk_date)))
      speaker_forms <- map2(day$speaker, day$title, \(s, t) {
        form_param(f, name = str_c(s, ": ", coalesce(t, "")), copies = copies)
      })
      render_forms(speaker_forms, str_c("talk_day_", talk_date))
    })
}

# 6. Canvas: the blank forms, and a page to download them from -----------
# Only the blank forms go up, never the talk-day forms with names on them.
blank_files <- c(forms$id, "all_peer_forms")
canvas_folders <- c(docx = "peer_forms_word", pdf = "peer_forms_pdf")
local_dirs <- c(docx = word_dir, pdf = pdf_dir)

# The files in a Canvas folder: name and id (none if there's no folder yet)
canvas_folder_files <- function(folder_path) {
  resp <- canvas_req() %>%
    req_url_path_append("courses", course_id, "folders", "by_path", folder_path) %>%
    req_error(is_error = \(resp) FALSE) %>%
    req_perform()
  if (resp_status(resp) != 200) {
    return(tibble(file = character(), id = character()))
  }
  folder_id <- resp_body_json(resp) %>% last() %>% pluck("id")
  files <- canvas_req() %>%
    req_url_path_append("folders", folder_id, "files") %>%
    canvas_get_all()
  tibble(
    file = map_chr(files, "display_name"),
    id = map_chr(files, \(x) sprintf("%.0f", x$id))
  )
}

if (!nzchar(Sys.getenv("CANVAS_API_KEY"))) {
  message("No Canvas token, so nothing uploaded. The forms are in ", output_dir)
} else {
  # Upload into the two folders
  for (ext in names(canvas_folders)) {
    ensure_folder(canvas_folders[[ext]])
    file.path(local_dirs[[ext]], str_c(blank_files, ".", ext)) %>%
      walk(\(path) upload_to_canvas(path, canvas_folders[[ext]]))
  }

  # What's in Canvas now, for the links
  in_canvas <- map(canvas_folders, canvas_folder_files)
  for (ext in names(canvas_folders)) {
    old <- setdiff(in_canvas[[ext]]$file, str_c(blank_files, ".", ext))
    if (length(old) > 0) {
      message(
        "In Canvas folder ", canvas_folders[[ext]], " but no longer made ",
        "(delete them in Canvas Files if you like): ",
        str_c(old, collapse = ", ")
      )
    }
  }

  file_link <- function(id, ext, text) {
    hit <- in_canvas[[ext]] %>% filter(file == str_c(id, ".", ext))
    if (nrow(hit) == 0) {
      return(str_c(text, " (not uploaded yet)"))
    }
    str_c(
      "<a href=\"/courses/", course_id, "/files/", hit$id[1],
      "/download?download_frd=1\">", text, "</a>"
    )
  }
  link_row <- function(id, title, when) {
    str_c(
      "<tr><td>", title, "</td><td>", when, "</td><td>",
      file_link(id, "docx", "Word"), "</td><td>",
      file_link(id, "pdf", "PDF"), "</td></tr>"
    )
  }

  page_html <- str_c(
    "<p>", html_escape(setting("peer_forms_page_intro")), "</p>",
    "<table style=\"width: 100%; border-collapse: collapse;\" border=\"1\" cellpadding=\"6\">",
    "<thead><tr><th>Form</th><th>When it's used</th><th>Word</th><th>PDF</th></tr></thead><tbody>",
    str_c(
      pmap_chr(
        list(forms$id, html_escape(forms$title), html_escape(forms$when)),
        link_row
      ),
      collapse = "\n"
    ),
    link_row("all_peer_forms", "<strong>All the forms</strong>", "One file, every form"),
    "</tbody></table>"
  )

  # A copy to look at, next to the other page previews
  preview_dir <- file.path(output_dir, "course_pages")
  dir.create(preview_dir, recursive = TRUE, showWarnings = FALSE)
  write_file(
    str_c(
      "<html><head><meta charset=\"utf-8\"><title>", page_title,
      "</title></head><body style=\"max-width: 50em; font-family: sans-serif;\">",
      "<h1>", page_title, "</h1>", page_html, "</body></html>"
    ),
    file.path(preview_dir, "peer-evaluation-forms.html")
  )

  upsert_page(page_title, page_html, str_c("^", page_title, "$"), get_pages())
}

message(
  "Done. dry_run = ", dry_run, ". Print from ", word_dir, " or ", pdf_dir
)
