# canvas_welcome_page.R
# Render welcome.qmd with Quarto and push it to a Canvas course as the
# front (home) page.
#
# ONE-TIME SETUP ----------------------------------------------------------
# 1. Put your token and Canvas address in ~/.Renviron (never in this script):
#      usethis::edit_r_environ()
#    then add these two lines, save, and restart R:
#      CANVAS_API_KEY=paste_your_token_here
#      CANVAS_BASE_URL=https://canvas.umn.edu
# 2. If this folder is a git repo, make sure .Renviron is never committed.
# 3. Packages: install.packages(c("tidyverse", "httr2", "xml2", "quarto"))
#
# Try this on a SANDBOX course first, not a live course with students.

library(tidyverse)
library(httr2)
library(xml2)
library(quarto)

# Settings ---------------------------------------------------------------
# The course ID is the number in the course URL:
#   https://canvas.umn.edu/courses/123456  ->  123456
course_id <- 123456
qmd_file <- "welcome.qmd"
html_file <- "welcome.html"
page_title <- "Welcome to BIOL 3810"

# Base request: every API call starts from this -------------------------
# Canvas now requires a User-Agent header; httr2 sends one, but naming
# it makes your calls easy to identify in Canvas logs.
canvas_req <- function() {
  request(Sys.getenv("CANVAS_BASE_URL")) %>%
    req_url_path_append("api", "v1") %>%
    req_auth_bearer_token(Sys.getenv("CANVAS_API_KEY")) %>%
    req_user_agent("UMD-course-scripts/0.1 (R httr2)")
}

# Step 1: check the token works -----------------------------------------
# 401 here = token is wrong, expired, or not loaded (restart R).
me <- canvas_req() %>%
  req_url_path_append("users", "self") %>%
  req_perform() %>%
  resp_body_json()

me$name

# Step 2: check you can see the course ----------------------------------
# 404 = wrong course ID; 403 = you are not a teacher in that course.
course <- canvas_req() %>%
  req_url_path_append("courses", course_id) %>%
  req_perform() %>%
  resp_body_json()

course$name

# Step 3: render the Quarto file to HTML --------------------------------
quarto_render(qmd_file, output_format = "html")

# Step 4: pull out just the page content --------------------------------
# Quarto writes a full web page (head, CSS, scripts). Canvas only wants
# the content inside <main>. We also drop Quarto's title block, because
# the Canvas page has its own title.
page_doc <- read_html(html_file)
main_node <- xml_find_first(page_doc, "//main[@id='quarto-document-content']")

main_node %>%
  xml_find_all(".//header[@id='title-block-header']") %>%
  xml_remove()

body_html <- main_node %>%
  xml_children() %>%
  map_chr(as.character) %>%
  str_c(collapse = "\n")

# Optional: save the fragment so you can see exactly what gets sent
write_file(body_html, "welcome_canvas_fragment.html")

# Step 5: create or update the course front page ------------------------
# PUT /courses/:id/front_page updates the current front page, or creates
# one if the course has none. Running this again just updates it.
front_page <- canvas_req() %>%
  req_url_path_append("courses", course_id, "front_page") %>%
  req_method("PUT") %>%
  req_body_json(list(
    wiki_page = list(
      title = page_title,
      body = body_html,
      published = TRUE
    )
  )) %>%
  req_perform() %>%
  resp_body_json()

front_page$html_url

# Step 6 (optional): make that page the course Home ---------------------
# Sets the course home view to "Pages Front Page". Skip this if you
# already set Home to the front page in Canvas Settings.
canvas_req() %>%
  req_url_path_append("courses", course_id) %>%
  req_method("PUT") %>%
  req_body_json(list(course = list(default_view = "wiki"))) %>%
  req_perform() %>%
  resp_status()

# Open the page in your browser to check it
browseURL(front_page$html_url)
