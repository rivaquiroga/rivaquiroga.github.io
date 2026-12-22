# Builds the landing page and the desktop from the files in content.

library(purrr)  
library(glue)
library(stringr)

LANGS <- c("en", "es")

# ----- paths------

project_dir <- function() {
  root <- Sys.getenv("QUARTO_PROJECT_DIR")
  if (nzchar(root)) return(root)
  root <- normalizePath(getwd())
  while (!file.exists(file.path(root, "_quarto.yml"))) {
    parent <- dirname(root)
    if (parent == root) stop("Could not find _quarto.yml")
    root <- parent
  }
  root
}

# Relative path from the page being rendered to the root of the site,
# Keeps links working both on rivaquiroga.cl and on a github.io/<repo>/ preview.

root_prefix <- function() {
  here <- normalizePath(getwd())
  root <- normalizePath(project_dir())
  rel <- str_sub(here, str_length(root) + 2)
  if (!nzchar(rel)) return("")
  str_dup("../", str_count(rel, "/") + 1)
}

content_path <- function(...) file.path(project_dir(), "content", ...)
read_content <- function(name) yaml::read_yaml(content_path(name))

# -----  translation ----

# A field can be a plain value (same in both languages) or a list with
# `en` and `es`. If the requested language is missing, use the other one.
tr <- function(x, lang) {
  if (!is.list(x)) return(x)
  x[[lang]] %||% x[[setdiff(LANGS, lang)[1]]]
}

strings <- function() {
  if (is.null(.cache$strings)) .cache$strings <- read_content("strings.yml")
  .cache$strings
}
.cache <- new.env()

s <- function(key, lang) tr(strings()[[key]], lang)

esc <- function(x) htmltools::htmlEscape(as.character(x))
esc_attr <- function(x) htmltools::htmlEscape(as.character(x), attribute = TRUE)

# ----- urls ----

routes <- function() read_content("routes.yml")
# Any item (project, talk, publication, course, workshop) with `show: false` is left out of the site, without deleting it from the YAML file.
visible <- function(items) discard(items %||% list(), \(x) isFALSE(x$show))

projects <- function() visible(read_content("projects.yml"))

lang_root <- function(lang) if (lang == "en") "" else "es/"

# URL of a window (`key`), or of a project inside the projects window.
page_url <- function(key, lang, project = NULL) {
  path <- paste0(root_prefix(), lang_root(lang))
  if (identical(key, "home")) return(if (nzchar(path)) path else "./")
  path <- paste0(path, tr(routes()[[key]], lang), "/")
  if (!is.null(project)) path <- paste0(path, tr(project$slug, lang), "/")
  path
}

# ------ utilities ----

# Sorts items by one of their fields, as text (dates are written 2025-06-01).
sort_by_field <- function(items, field, decreasing = FALSE) {
  keys <- map_chr(items, \(x) as.character(x[[field]] %||% "0"))
  items[order(keys, decreasing = decreasing)]
}
by_date <- function(items) sort_by_field(items, "date", decreasing = TRUE)

year_of <- function(x) str_sub(as.character(x$date %||% ""), 1, 4)

# "hola, me llamo Riva." -> first: "hola, me llamo", last: "Riva."
split_last_word <- function(text) {
  words <- str_split_1(text, " ")
  list(first = str_flatten(head(words, -1), " "), last = tail(words, 1))
}

# links

link_buttons <- function(links, lang) {
  if (is.null(links) || length(links) == 0) return("")
  # A map becomes a list of one-link entries, the same as the second way.
  if (!is.null(names(links))) links <- unname(imap(links, \(url, type) set_names(list(url), type)))
  labels <- strings()$link
  btns <- map_chr(links, \(l) {
    type <- setdiff(names(l), "label")[1]
    label <- tr(l$label %||% labels[[type]] %||% type, lang)
    ico <- pluck(labels, type, "icon", .default = "link")
    glue('<a class="link-btn" href="{esc_attr(l[[type]])}" target="_blank" rel="noopener">',
         '<img class="link-ico" src="{root_prefix()}assets/icons/link-{ico}.svg" alt="" height="14">',
         '<span>{esc(label)}</span></a>')
  })
  glue('<div class="link-row">{str_flatten(btns)}</div>')
}

# Parts of a line of metadata (event, year...) with a dash between them.
# The last word of each part is kept together with the dash after it, so a line never starts with a dash.

SEP <- '<span class="sep" aria-hidden="true"></span>'
meta_html <- function(parts) {
  parts <- unlist(parts)
  parts <- parts[!is.na(parts) & nzchar(parts)]
  if (length(parts) == 0) return("")
  html <- imap_chr(parts, \(part, i) {
    if (i == length(parts)) return(esc(part))
    w <- split_last_word(part)
    lead <- if (nzchar(w$first)) paste0(esc(w$first), " ") else ""
    glue('{lead}<span class="nowrap">{esc(w$last)}{SEP}</span>')
  })
  str_flatten(html)
}

md_file <- function(path) {
  if (!file.exists(path)) return("")
  str_flatten(readLines(path, warn = FALSE, encoding = "UTF-8"), "\n")
}

PANDOC_ARGS <- c("--from", "markdown", "--to", "html", "--wrap=none", "--section-divs")


# Every page shows every window, so the same file is converted once per page.
# The result is kept in .cache/md/. A file is converted again only when it changes


md_html <- function(path, prefix) {
  if (!file.exists(path)) return("")
  key <- paste(tools::md5sum(path), prefix, str_flatten(PANDOC_ARGS, " "))
  cached <- file.path(project_dir(), ".cache", "md", paste0(rlang::hash(key), ".html"))
  if (file.exists(cached)) {
    out <- md_file(cached)
  } else {
    quarto <- Sys.getenv("QUARTO_BIN_PATH")
    quarto <- if (nzchar(quarto)) file.path(quarto, "quarto") else "quarto"
    out <- system2(quarto, c("pandoc", shQuote(path), PANDOC_ARGS, paste0("--id-prefix=", prefix)),
                   stdout = TRUE)
    out <- str_flatten(out, "\n")
    dir.create(dirname(cached), recursive = TRUE, showWarnings = FALSE)
    writeLines(out, cached, useBytes = TRUE)
  }
  # [bio.txt](win:bio) links to a window of the desktop, which opens in place.
  # Done after the cache, because the URL depends on the page being rendered.
  lang <- if (str_detect(path, "\\.es\\.md$")) "es" else "en"
  keys <- unique(str_match_all(out, 'href="win:([a-z]+)"')[[1]][, 2])
  reduce(keys, .init = out, \(html, k) str_replace_all(
    html, fixed(paste0('href="win:', k, '"')), glue('href="{esc_attr(page_url(k, lang))}" data-win="{k}"')))
}

# Markdown text (from a YAML field) -> HTML, through md_html()
md_text <- function(text, prefix, lang) {
  src <- file.path(project_dir(), ".cache", "src", paste0(rlang::hash(text), ".", lang, ".md"))
  if (!file.exists(src)) {
    dir.create(dirname(src), recursive = TRUE, showWarnings = FALSE)
    writeLines(enc2utf8(text), src, useBytes = TRUE)
  }
  md_html(src, prefix)
}

# One line of Markdown (a phrase in random.yml) -> HTML without the <p> around it, so it stays inline.
md_inline <- function(text, lang) {
  md_text(text, "random-", lang) |> str_trim() |> str_remove("^<p>") |> str_remove("</p>$")
}

# A short introduction above a list. Markdown, so it can have links.
intro_html <- function(x, lang, prefix) {
  text <- tr(x, lang)
  if (is.null(text) || !nzchar(str_trim(text))) return("")
  glue('<div class="list-intro">{md_text(text, prefix, lang)}</div>')
}

# Lets long file names wrap after "-" or "." instead of in the middle of a word.
breakable <- function(x) str_replace_all(esc(x), "([-.])", "\\1<wbr>")

html_block <- function(...) paste0("\n```{=html}\n", paste0(..., collapse = ""), "\n```\n")

icon <- function(name, alt = "") {
  glue('<img src="{root_prefix()}assets/icons/{name}.svg" alt="{esc_attr(alt)}" width="60" height="60">')
}

# -------------------------------------------------------------- windows ----

# Opening and closing markup of a window. 

BAR_COLOURS <- c("amber", "teal", "mint")
# `dialog = TRUE` is a small fixed box, like an "about" box: the bar has only the x, and the title is there for screen readers only.
window_open <- function(key, lang, open, extra_class = "", dialog = FALSE) {
  bar <- read_content("desktop.yml")$bars[[key]] %||% "amber"
  if (!bar %in% BAR_COLOURS) stop("desktop.yml: bar colour of '", key, "' must be one of ", str_flatten(BAR_COLOURS, ", "))
  open_class <- if (identical(open, key)) " .is-open" else ""
  if (dialog) extra_class <- paste0(extra_class, " .is-dialog")
  title <- esc_attr(s(paste0("title_", key), lang))
  url <- esc_attr(page_url(key, lang))
  paste0("\n", glue(':::: {{#win-{key} .window .win-{key} .bar-{bar}{open_class}{extra_class} ',
                    'data-key="{key}" data-title="{title}" data-url="{url}"}}'), "\n",
         html_block(window_bar(key, lang, dialog)))
}

# The title bar

X_PIXELS <- paste0('<svg viewBox="0 0 5 5" shape-rendering="crispEdges" aria-hidden="true"><path fill="#004541" ',
                   'd="M0 0h1v1H0zM4 0h1v1H4zM1 1h1v1H1zM3 1h1v1H3zM2 2h1v1H2zM1 3h1v1H1zM3 3h1v1H3zM0 4h1v1H0zM4 4h1v1H4z"/></svg>')
window_bar <- function(key, lang, dialog = FALSE) {
  close <- esc_attr(s("close", lang))
  max <- esc_attr(s("maximize", lang))
  title <- esc(s(paste0("title_", key), lang))
  middle <- if (dialog) {
    glue('<span class="stripes"></span><h2 class="window-title sr-only" id="wintitle-{key}">{title}</h2>')
  } else {
    glue('<span class="stripes"></span><h2 class="window-title" id="wintitle-{key}">{title}</h2><span class="stripes"></span>',
         '<button type="button" class="win-btn win-max" aria-label="{max}" title="{max}"><span></span></button>')
  }
  glue('<div class="window-bar">',
       '<a class="win-btn win-close" href="{esc_attr(page_url("home", lang))}" aria-label="{close}" title="{close}">{X_PIXELS}</a>',
       '{middle}</div>')
}
window_close <- function() "\n::::\n"

path_bar <- function(key, lang, note = "selection") {
  title <- s(paste0("title_", key), lang)
  glue('<div class="window-path"><span>~/{esc(title)}</span><span>{esc(s(note, lang))}</span></div>')
}

win_now <- function(lang, open) {
  paste0(
    window_open("now", lang, open),
    html_block('<div class="window-body prose">',
               md_html(content_path(paste0("now.", lang, ".md")), "now-"), "</div>"),
    window_close()
  )
}

# help.txt / ayuda.txt

win_help <- function(lang, open) {
  paste0(
    window_open("help", lang, open),
    html_block('<div class="window-body prose help">',
               md_html(content_path(paste0("help.", lang, ".md")), "help-"), "</div>"),
    window_close()
  )
}

win_bio <- function(lang, open) {
  bio <- read_content("bio.yml")
  block <- function(id, label, text) glue(
    '<div class="bio-block"><div class="bio-head"><span class="px-label">{esc(label)}</span>',
    '<button type="button" class="copy-btn" data-copy="{id}" data-done="{esc_attr(s("copied", lang))}">{esc(s("copy", lang))}</button></div>',
    '<p id="{id}">{esc(text)}</p></div>')
  paste0(
    window_open("bio", lang, open),
    html_block(
      '<div class="window-body">',
      glue('<p class="note">{esc(s("bio_note", lang))}</p>'),
      block("bio-short", s("bio_short", lang), tr(bio$short, lang)),
      block("bio-long", s("bio_long", lang), tr(bio$long, lang)),
      "</div>"),
    window_close()
  )
}

win_random <- function(lang, open) {
  items <- map_chr(read_content("random.yml") %||% list(), \(x) glue("<li>{md_inline(tr(x, lang), lang)}</li>"))
  paste0(
    window_open("random", lang, open),
    html_block(glue(
      '<div class="window-body random">',
      '<ul class="random-list">{str_flatten(items)}</ul>',
      '<button type="button" class="random-next px-btn">{esc(s("another", lang))}</button>',
      "</div>")),
    window_close()
  )
}

# Talks, publications and teaching share the same list layout.

item_list <- function(items, lang, meta_fun, extra_fun = NULL, attr_fun = NULL) {
  rows <- map_chr(items, \(x) {
    extra <- if (is.null(extra_fun)) "" else extra_fun(x)
    attrs <- if (is.null(attr_fun)) "" else attr_fun(x)
    glue('<li class="item"{attrs}><span class="item-title">{esc(tr(x$title, lang))}</span>{extra}',
         '<span class="item-meta">{meta_html(meta_fun(x))}</span>{note_html(x, lang)}{link_buttons(x$links, lang)}</li>')
  })
  glue('<ul class="item-list">{str_flatten(rows)}</ul>')
}

list_window <- function(key, lang, open, items, meta_fun, footer = "", extra_fun = NULL, body = NULL,
                        note = "selection", attr_fun = NULL) {
  body <- body %||% item_list(by_date(visible(items)), lang, meta_fun, extra_fun, attr_fun)
  paste0(
    window_open(key, lang, open),
    html_block(
      path_bar(key, lang, note),
      glue('<div class="window-body">{body}</div>'),
      footer),
    window_close()
  )
}

# Metadata of a talk

talk_meta <- function(x, lang, when) {
  # The type goes in parentheses after the event: "IRSC (keynote)".
  event <- unlist(tr(x$event, lang))
  if (!is.null(x$type) && length(event)) {
    type <- tr(strings()$talk_type[[x$type]] %||% x$type, lang)
    event[length(event)] <- glue("{event[length(event)]} ({type})")
  }
  parts <- c(event, tr(x$location, lang), when)
  if (!is.null(x$language) && x$language != lang) {
    name <- tr(strings()$language_name[[x$language]], lang)
    parts <- c(parts, str_replace(s("in_language", lang), fixed("{language}"), name))
  }
  parts
}

# Talks (and agenda entries) with a date from today on are "upcoming". 
# A date with only a month (2027-03) counts as upcoming until the month ends.
# SITE_TODAY=2027-01-01 quarto render pretends today is another day.

today <- function() Sys.getenv("SITE_TODAY", as.character(Sys.Date()))
until_of <- function(x) as.character(x$to %||% x$end %||% x$from %||% x$date %||% "")
is_upcoming <- function(x) {
  d <- until_of(x)
  nzchar(d) && d >= str_sub(today(), 1, str_length(d))
}

win_talks <- function(lang, open) {
  list_window("talks", lang, open, read_content("talks.yml"),
              \(x) talk_meta(x, lang, year_of(x)), extra_fun = authors_html)
}

# "2027-03-15" -> "15 marzo 2027"; with an end date "15–17 marzo 2027".
day_of <- function(d) as.integer(str_sub(d, 9, 10))
date_long <- function(d, lang) {
  d <- as.character(d)
  if (str_length(d) < 10) return(month_year(d, lang))
  paste(day_of(d), month_year(d, lang))
}
date_range <- function(from, to, lang) {
  from <- as.character(from)
  if (is.null(to) || str_length(from) < 10) return(date_long(from, lang))
  to <- as.character(to)
  same_year <- str_sub(from, 1, 4) == str_sub(to, 1, 4)
  same_month <- str_sub(from, 1, 7) == str_sub(to, 1, 7)
  if (same_month) return(glue("{day_of(from)}–{date_long(to, lang)}"))
  if (same_year) return(glue("{day_of(from)} {month_name(from, lang)} – {date_long(to, lang)}"))
  glue("{date_long(from, lang)} – {date_long(to, lang)}")
}

note_html <- function(x, lang) {
  if (is.null(x$note)) "" else glue('<span class="item-note">{esc(tr(x$note, lang))}</span>')
}

# Upcoming: where I'll be, from content/agenda.yml, soonest first.

win_upcoming <- function(lang, open) {
  items <- read_content("agenda.yml") |> visible() |> keep(is_upcoming) |> sort_by_field("from")
  rows <- map_chr(items, \(x) {
    where <- tr(x$where, lang)
    title <- tr(x$title, lang) %||% where
    meta <- c(date_range(x$from, x$to, lang), if (!is.null(x$title)) where)
    glue('<li class="item" data-until="{esc_attr(until_of(x))}"><span class="item-title">{esc(title)}</span>',
         '<span class="item-meta">{meta_html(meta)}</span>{note_html(x, lang)}{link_buttons(x$links, lang)}</li>')
  })
  hidden <- if (length(items)) " hidden" else ""
  body <- glue('<ul class="item-list agenda">{str_flatten(rows)}</ul>',
               '<p class="empty"{hidden}>{esc(s("upcoming_empty", lang))}</p>')
  list_window("upcoming", lang, open, NULL, NULL, body = body, note = "upcoming_note")
}

# Bookmarks

bookmark_html <- function(x, lang) {
  types <- strings()$bookmark_type
  meta <- if (!is.null(x$type)) tr(types[[x$type]] %||% x$type, lang)
  authors <- if (is.null(x$author)) "" else
    glue('<span class="item-authors">{esc(str_flatten(unlist(x$author), ", "))}</span>')
  glue('<li class="item"><a class="item-title" href="{esc_attr(x$url %||% "#")}" target="_blank" rel="noopener">{esc(tr(x$title, lang))}</a>',
       '{authors}<span class="item-meta">{meta_html(meta)}</span>{note_html(x, lang)}</li>')
}

win_bookmarks <- function(lang, open) {
  data <- read_content("bookmarks.yml")
  # With an intro the file has `intro:` and `sections:`; without one it can
  # also be just the list of sections.
  if (is.null(names(data))) data <- list(sections = data)
  sections <- data$sections |>
    visible() |>
    map(\(sec) { sec$items <- visible(sec$items %||% list()); sec }) |>
    keep(\(sec) length(sec$items) > 0)
  html <- map_chr(sections, \(sec) glue(
    '<section class="bm-section"><h3 class="bm-heading">{esc(tr(sec$section, lang))}</h3>',
    '<ul class="item-list bookmarks">{str_flatten(map_chr(sec$items, bookmark_html, lang = lang))}</ul></section>'))
  empty <- if (length(sections)) "" else glue('<p class="empty">{esc(s("bookmarks_empty", lang))}</p>')
  body <- paste0(intro_html(data$intro, lang, "bm-intro-"), str_flatten(html), empty)
  list_window("bookmarks", lang, open, NULL, NULL, body = body, note = "bookmarks_note")
}

# about.txt / acerca.txt

win_about <- function(lang, open) {
  logo <- glue('<img class="about-logo" src="{root_prefix()}assets/icons/about-logo.svg" alt="" width="109" height="96">')
  updated <- glue('<p class="about-updated">{esc(s("updated", lang))}: {date_long(today(), lang)}</p>')
  paste0(
    window_open("about", lang, open, dialog = TRUE),
    html_block('<div class="window-body about-box">', logo,
               '<p class="about-name">rivaquiroga.cl</p>',
               md_html(content_path(paste0("about.", lang, ".md")), "about-"), updated, "</div>"),
    window_close()
  )
}

# Authors that are me, shown in bold.
ME <- c("Quiroga, R.")

authors_html <- function(x) {
  if (is.null(x$authors)) return("")
  names <- map_chr(unlist(x$authors), \(a) if (a %in% ME) glue("<strong>{esc(a)}</strong>") else esc(a))
  glue('<span class="item-authors">{str_flatten(names, ", ")}</span>')
}

win_publications <- function(lang, open) {
  meta <- \(x) c(tr(x$venue, lang), year_of(x))
  orcid <- read_content("social.yml") |> detect(\(x) x$id == "orcid") |> pluck("url", .default = "#")
  footer <- if (orcid == "#") "" else
    glue('<div class="window-foot"><a href="{esc_attr(orcid)}" target="_blank" rel="noopener">{esc(s("see_all_orcid", lang))}</a></div>')
  list_window("publications", lang, open, read_content("publications.yml"), meta, footer, authors_html)
}

# "2025-06" -> "junio 2025" / "June 2025"; "2025" -> "2025".
MONTHS <- list(
  en = c("January", "February", "March", "April", "May", "June", "July",
         "August", "September", "October", "November", "December"),
  es = c("enero", "febrero", "marzo", "abril", "mayo", "junio", "julio",
         "agosto", "septiembre", "octubre", "noviembre", "diciembre"))
month_name <- function(d, lang) MONTHS[[lang]][as.integer(str_sub(d, 6, 7))]
month_year <- function(date, lang) {
  d <- as.character(date)
  if (str_length(d) < 7) return(str_sub(d, 1, 4))
  paste(month_name(d, lang), str_sub(d, 1, 4))
}

# Teaching has two groups: courses and workshops

win_teaching <- function(lang, open) {
  t <- read_content("teaching.yml")
  courses <- t$courses |> visible() |> sort_by_field("since", decreasing = TRUE)
  since <- \(x) str_replace(s("since", lang), fixed("{year}"), as.character(x$since))
  # Each group: its heading, its intro (if any), its list. A group with
  # nothing to show is left out, intro included.
  group <- function(label, intro, prefix, items, meta) if (length(items) == 0) "" else
    glue('<h3 class="list-group">{esc(label)}</h3>{intro_html(intro, lang, prefix)}{item_list(items, lang, meta)}')
  body <- paste0(
    group(s("courses", lang), t$courses_intro, "courses-intro-", courses,
          \(x) c(tr(x$institution, lang), if (!is.null(x$since)) since(x))),
    group(s("workshops", lang), t$workshops_intro, "workshops-intro-", by_date(visible(t$workshops)),
          \(x) c(tr(x$institution, lang), month_year(x$date, lang))))
  list_window("teaching", lang, open, NULL, NULL, body = body)
}

# The projects window holds a grid of files 

win_projects <- function(lang, open) {
  ps <- projects()
  current <- if (str_starts(open, "projects/")) str_remove(open, "^projects/") else NULL
  win_key_open <- if (str_starts(open, "projects")) "projects" else open
  files <- map_chr(ps, \(p) glue(
    '<a class="file" href="{esc_attr(page_url("projects", lang, p))}" data-project="{p$id}">',
    '{icon("file")}<span>{breakable(tr(p$file, lang))}</span></a>'))
  details <- map_chr(ps, \(p) {
    open_class <- if (identical(current, p$id)) " .is-open" else ""
    url <- esc_attr(page_url("projects", lang, p))
    file <- esc_attr(tr(p$file, lang))
    paste0(
      "\n", glue('::: {{.project-detail{open_class} data-project="{p$id}" data-url="{url}" data-file="{file}"}}'), "\n",
      html_block(glue('<h3>{esc(tr(p$title, lang))}</h3><p class="item-meta">{meta_html(tr(p$role, lang))}</p>')),
      html_block(md_html(content_path("projects", paste0(p$id, ".", lang, ".md")), paste0(p$id, "-")),
                 link_buttons(p$links, lang)),
      "\n:::\n")
  })
  title <- esc(s("title_projects", lang))
  paste0(
    window_open("projects", lang, win_key_open, if (!is.null(current)) " .show-detail" else ""),
    html_block(glue(
      '<div class="window-path"><span class="path-folder">~/{title}</span>',
      '<button type="button" class="project-back">{esc(s("back_to", lang))} {title}</button>',
      '<span>{esc(s("selection", lang))}</span></div>',
      '<div class="window-body"><div class="file-grid">{str_flatten(files)}</div>')),
    "\n::: {.project-details .prose}\n", str_flatten(details), "\n:::\n",
    html_block("</div>"),
    window_close()
  )
}

win_trash <- function(lang, open) {
  files <- map_chr(visible(read_content("trash.yml")), \(x) {
    inner <- glue("{icon(x$id)}<span>{esc(tr(x$name, lang))}</span>")
    if (is.null(x$url)) glue('<span class="file still">{inner}</span>')
    else glue('<a class="file" href="{esc_attr(x$url)}" target="_blank" rel="noopener me">{inner}</a>')
  })
  paste0(
    window_open("trash", lang, open),
    html_block(glue('<div class="window-body trash-body">{str_flatten(files)}</div>')),
    window_close()
  )
}

# -------desktop ----

desktop_icon <- function(key, lang, img) {
  glue('<a class="icon" href="{esc_attr(page_url(key, lang))}" data-win="{key}">',
       '{icon(img)}<span>{esc(s(paste0("title_", key), lang))}</span></a>')
}

# ------ menus ----

# Entries that open a window are plain links, so they work without JavaScript.

menu_win <- function(key, lang, label = s(paste0("title_", key), lang)) {
  glue('<a class="menu-entry" href="{esc_attr(page_url(key, lang))}" data-win="{key}">{esc(label)}</a>')
}
menu_action <- function(action, lang, label_key = action) {
  glue('<button type="button" class="menu-entry" data-action="{action}">{esc(s(label_key, lang))}</button>')
}
menu_sep <- '<span class="menu-sep" aria-hidden="true"></span>'
menu_label <- function(text) glue('<span class="menu-label">{esc(text)}</span>')
menu <- function(cls, label, entries, button = esc(label)) {
  glue('<span class="menu-wrap {cls}">',
       '<button type="button" class="menu-item" aria-expanded="false" aria-label="{esc_attr(label)}">{button}</button>',
       '<span class="menu-pop">{str_flatten(entries)}</span></span>')
}

# Order of the desktop icons and of the windows in the menus: content/desktop.yml.

desktop_layout <- function() read_content("desktop.yml")

# An icon of desktop.yml with `link:` is not a window

layout_item <- function(layout, key) detect(c(layout$folders, layout$files, list(layout$trash)), \(x) identical(x$key, key))
link_url <- function(x, lang) paste0(root_prefix(), tr(x$link, lang))

menus_html <- function(lang) {
  layout <- desktop_layout()
  # Folders get a slash before their name ("/projects"), so they can be told apart from files 
  folders <- c(map_chr(layout$folders, "key"), layout$trash$key)
  windows <- map_chr(unlist(layout$menu), \(k) {
    label <- s(paste0("title_", k), lang)
    if (k %in% folders) label <- paste0("/", label)
    item <- layout_item(layout, k)
    if (!is.null(item$link)) {
      glue('<a class="menu-entry" href="{esc_attr(link_url(item, lang))}">{esc(label)}</a>')
    } else menu_win(k, lang, label)
  })
  help <- c(menu_win("help", lang, s("how_to_use", lang)), menu_win("about", lang, s("about_site", lang)))
  exit <- glue('<a class="menu-entry" href="{esc_attr(page_url("home", lang))}">{esc(s("exit", lang))}</a>')
  open_sub <- glue(
    '<span class="menu-sub"><button type="button" class="menu-entry has-sub" aria-expanded="false">{esc(s("menu_open", lang))}</button>',
    '<span class="menu-pop">{str_flatten(windows)}</span></span>')
  file <- menu("hide-narrow", s("menu_file", lang), c(
    open_sub,
    menu_sep, menu_action("close-all", lang, "close_all"),
    menu_sep, exit))
  view <- menu("hide-narrow", s("menu_view", lang), c(
    menu_win("upcoming", lang), menu_win("bookmarks", lang),
    menu_sep, menu_action("screensaver", lang)))
  helpm <- menu("hide-narrow", s("menu_help", lang), help)
  # On phones the three menus become one.
  burger <- '<svg viewBox="0 0 7 6" width="21" height="18" shape-rendering="crispEdges" aria-hidden="true"><path fill="currentColor" d="M0 0h7v1H0zM0 2.5h7v1H0zM0 5h7v1H0z"/></svg>'
  all <- menu("menu-all show-narrow", s("menu_all", lang), c(
    menu_label(s("menu_windows", lang)), windows,
    menu_sep, menu_label(s("menu_help", lang)), help,
    menu_sep, menu_action("screensaver", lang), exit),
    button = burger)
  paste0(all, file, view, helpm)
}

# A pixel map pin: where I'll be soon.

PIN <- paste0(
  '<svg viewBox="0 0 7 10" width="14" height="20" shape-rendering="crispEdges" aria-hidden="true">',
  '<path fill="#004541" d="M2 0h3v1H2zM1 1h5v1H1zM0 2h2v2H0zM5 2h2v2H5zM0 4h7v1H0zM1 5h5v2H1zM2 7h3v2H2zM3 9h1v1H3z"/>',
  '<path fill="#f29f00" d="M2 2h3v2H2z"/></svg>')

desktop <- function(lang = "en", open = "now") {
  other <- setdiff(LANGS, lang)
  other_url <- if (str_starts(open, "projects/")) {
    p <- detect(projects(), \(x) x$id == str_remove(open, "^projects/"))
    page_url("projects", other, p)
  } else page_url(open, other)

  # Data for desktop.js: window URLs, project URLs and interface text.
  window_urls <- \(l) imap(routes(), \(route, k) page_url(k, l))
  project_urls <- \(l) projects() |> set_names(map_chr(projects(), "id")) |> map(\(p) page_url("projects", l, p))
  data <- list(
    lang = lang,
    urls = window_urls(lang),
    projects = project_urls(lang),
    text = list(close = s("close", lang), maximize = s("maximize", lang), restore = s("restore", lang),
                hint = s("screensaver_hint", lang), chile = s("chile_time", lang),
                screensaver = s("screensaver", lang)),
    other = list(urls = window_urls(other), projects = project_urls(other))
  )

  home <- esc_attr(page_url("home", lang))
  upcoming <- esc_attr(s("title_upcoming", lang))
  menubar <- glue(
    '<header class="menubar">',
    '<a class="name" href="{home}">Riva Quiroga</a>',
    '{menus_html(lang)}',
    '<a class="where-btn" href="{esc_attr(page_url("upcoming", lang))}" data-win="upcoming" title="{upcoming}" aria-label="{upcoming}">{PIN}</a>',
    '<button type="button" class="clock-btn" title="{esc_attr(s("screensaver", lang))}" aria-label="{esc_attr(s("chile_time", lang))}: {esc_attr(s("screensaver", lang))}"><span class="clock">--:--</span> ',
    '<span class="clock-label">{SEP}{esc(s("chile_time", lang))}</span></button>',
    '<a class="lang-switch" href="{esc_attr(other_url)}" hreflang="{other}">{esc(s("lang_switch", lang))}</a>',
    "</header>")

  layout <- desktop_layout()
  icon_of <- function(x) if (identical(x$key, "home")) {
    # The landing page is not a window: a plain link.
    glue('<a class="icon icon-home" href="{home}">{icon(x$icon)}<span>{esc(s("home", lang))}</span></a>')
  } else if (!is.null(x$link)) {
    glue('<a class="icon" href="{esc_attr(link_url(x, lang))}">{icon(x$icon)}<span>{esc(s(paste0("title_", x$key), lang))}</span></a>')
  } else desktop_icon(x$key, lang, x$icon)
  column <- \(items) str_flatten(map_chr(items, icon_of))
  trash <- if (is.null(layout$trash)) "" else glue('<nav class="icons icons-trash">{icon_of(layout$trash)}</nav>')
  icons <- glue(
    '<nav class="icons icons-folders">{column(layout$folders)}</nav>',
    '<nav class="icons icons-files">{column(layout$files)}</nav>',
    '{trash}')

  root <- root_prefix()
  out <- paste0(
    "\n", glue(':::::: {{.desktop .grid-bg data-lang="{lang}" data-open="{open}"}}'), "\n",
    html_block(menubar, icons,
               '<script type="application/json" id="desktop-data">',
               jsonlite::toJSON(data, auto_unbox = TRUE, null = "null"), "</script>"),
    win_now(lang, open),
    win_bio(lang, open),
    win_random(lang, open),
    win_talks(lang, open),
    win_projects(lang, open),
    win_publications(lang, open),
    win_teaching(lang, open),
    win_trash(lang, open),
    win_upcoming(lang, open),
    win_bookmarks(lang, open),
    win_help(lang, open),
    win_about(lang, open),
    "\n::::::\n",
    html_block(glue('<script src="{root}assets/desktop.js" defer></script>'))
  )
  cat(out)
}

# -------- landing ----

# "> hola, me llamo Riva." with a blinking cursor kept next to the last word.
hello_html <- function(text) {
  w <- split_last_word(text)
  lead <- if (nzchar(w$first)) paste0(esc(w$first), " ") else ""
  glue('<p class="hello"><span class="prompt">&gt; </span>{lead}',
       '<span class="last">{esc(w$last)}<span class="cursor" aria-hidden="true"></span></span></p>')
}

landing <- function(lang = "en") {
  other <- setdiff(LANGS, lang)
  root <- root_prefix()
  social <- map_chr(read_content("social.yml"), \(x) glue(
    '<a class="social-btn" href="{esc_attr(x$url)}" target="_blank" rel="me noopener">',
    '<img src="{root}assets/icons/{x$id}.svg" alt="" width="24" height="24"><span>{esc(x$name)}</span></a>'))
  cat(html_block(glue(
    '<main class="landing grid-bg">',
    '<header class="landing-top">',
    '<a class="lang-btn" href="{esc_attr(page_url("home", other))}" hreflang="{other}" lang="{other}">',
    '<span class="lang-code" aria-hidden="true">{str_to_upper(other)}</span>{esc(s("lang_switch", lang))}</a></header>',
    '<div class="trail trail-landing" aria-hidden="true"></div>',
    '<section class="hero boxed">',
    '{hello_html(s("hello", lang))}',
    '<p class="tagline">{esc(s("tagline", lang))}</p>',
    '<a class="cta" href="{esc_attr(page_url("now", lang))}"><span class="cta-arrow" aria-hidden="true"></span><span>{esc(s("cta", lang))}</span></a>',
    "</section>",
    '<nav class="social boxed" aria-label="Social">{str_flatten(social)}</nav>',
    "</main>",
    '<script src="{root}assets/trail.js" defer></script>'
  )))
}
