# 01_welcome_page.R
# Render pages/welcome.qmd and push it to Canvas as the course front page.
# Rerun any time you edit welcome.qmd.

source(here::here("R", "00_setup.R"))
library(xml2)
library(quarto)

dry_run <- FALSE   # this one only touches the front page

page_title <- "Welcome to BIOL 3987"
qmd_file   <- here("pages", "welcome.qmd")
html_file  <- here("pages", "welcome.html")

# 1. Check the token and the course --------------------------------------
# 401 = token wrong/expired/not loaded; 404 = wrong course ID
canvas_req() %>%
  req_url_path_append("courses", course_id) %>%
  req_perform() %>%
  resp_body_json() %>%
  pluck("name")

# 2. Render and keep just the page content -------------------------------
quarto_render(
  qmd_file,
  output_format  = "html",
  execute_params = list(course_id = course_id)
)

page_doc  <- read_html(html_file)
main_node <- xml_find_first(page_doc, "//main[@id='quarto-document-content']")

main_node %>%
  xml_find_all(".//header[@id='title-block-header']") %>%
  xml_remove()

body_html <- main_node %>%
  xml_children() %>%
  map_chr(as.character) %>%
  str_c(collapse = "\n")

dir.create(output_dir, showWarnings = FALSE)
write_file(body_html, file.path(output_dir, "welcome_canvas_fragment.html"))

# 3. Create or update the front page -------------------------------------
front_page <- canvas_send(
  path_parts = list("courses", course_id, "front_page"),
  body = list(wiki_page = list(
    title     = page_title,
    body      = body_html,
    published = TRUE
  )),
  method = "PUT",
  label  = "update front page"
)

# 4. Make the front page the course Home (only needed once) ---------------
canvas_send(
  path_parts = list("courses", course_id),
  body   = list(course = list(default_view = "wiki")),
  method = "PUT",
  label  = "set course home to front page"
)

if (!is.null(front_page)) browseURL(front_page$html_url)
