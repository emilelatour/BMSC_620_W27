# Post a class to the course website.
#
# Moves that day's files out of _staging/w27/ and into the site. The schedule
# shows a link only when its file is in the site, so links turn on by themselves.
#
# To post a class:
#   source("post_class.R")
#   post_class("w1d1", dry_run = TRUE)  # list the files without moving them
#   post_class("w1d1")                  # week 1, day 1 (Monday)
#   post_class(c("w2d1", "w2d2"))       # a whole week
#
# Then make the slide PDFs (see make_pdfs() at the bottom of this file):
#   make_pdfs("w1d1")
#
# Then, in the Terminal:
#   rm -rf _site && quarto publish gh-pages
#
# Deleting _site first (it is only rendered output) keeps old files from an
# earlier render from being published.
#
# Files are moved, not copied, so there is only ever one version to edit.
# After posting, edit the file in lessons/, key_info/, or code_along/.

post_class <- function(class, dry_run = FALSE) {

  staging  <- here::here("_staging", "w27")
  schedule <- read.csv(here::here("schedule_data.csv"),
                       colClasses = "character", na.strings = "",
                       encoding = "UTF-8")

  # Check the class names first, so a typo doesn't post half a week
  valid <- unique(grep("^w[0-9]+d[0-9]$", schedule$date_var, value = TRUE))
  bad   <- setdiff(class, valid)
  if (length(bad) > 0) {
    stop("Not in schedule_data.csv: ", paste(bad, collapse = ", "),
         ". Use names like \"w1d1\".", call. = FALSE)
  }

  # Files the schedule lists for these classes
  rows  <- schedule[schedule$date_var %in% class, ]
  # (not slides_pdf: make_pdfs() creates those after posting)
  files <- unlist(rows[c("key_info", "slides_qmd", "code_along")])
  files <- unique(files[!is.na(files)])

  # Files linked from the Key Info pages (some decks are only linked there)
  for (page in grep("^key_info/", files, value = TRUE)) {
    path <- c(file.path(staging, page), here::here(page))
    path <- path[file.exists(path)]
    if (length(path) == 0) next
    text  <- readLines(path[1], warn = FALSE, encoding = "UTF-8")
    links <- regmatches(text, gregexpr("(?<=\\]\\(/)(lessons|code_along)/[^)#]+",
                                       text, perl = TRUE))
    files <- unique(c(files, unlist(links)))
  }

  # For slides, take the whole lesson folder so images come along.
  # Skip rendered output, which Quarto makes again.
  is_lesson <- grepl("^lessons/", files)
  in_folder <- unlist(lapply(unique(dirname(files[is_lesson])), function(d) {
    f <- list.files(file.path(staging, d), recursive = TRUE)
    f <- f[!grepl("(_files|_cache)/|\\.html$", f)]
    if (length(f) > 0) file.path(d, f)
  }))
  files <- unique(c(files, in_folder))

  staged <- file.exists(file.path(staging, files))
  posted <- file.exists(here::here(files))

  missing <- files[!staged & !posted]
  if (length(missing) > 0) {
    stop("Nothing was posted. Can't find:\n",
         paste0("  ", missing, collapse = "\n"), call. = FALSE)
  }

  # Never replace a file that is already on the site
  both <- files[staged & posted]
  if (length(both) > 0) {
    warning("Already on the site, so the _staging copy was left alone:\n",
            paste0("  ", both, collapse = "\n"), call. = FALSE)
  }

  to_move <- files[staged & !posted]
  if (length(to_move) == 0) {
    message("Nothing new to post for ", paste(class, collapse = ", "), ".")
    return(invisible(character()))
  }

  if (dry_run) {
    message("Would post:\n", paste0("  ", to_move, collapse = "\n"))
    return(invisible(to_move))
  }

  for (f in to_move) {
    from <- file.path(staging, f)
    to   <- here::here(f)
    dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)
    if (!file.rename(from, to)) stop("Couldn't move ", f, call. = FALSE)

    # A theme path set for rendering inside _staging/ breaks once posted
    if (grepl("\\.qmd$", to)) {
      text  <- readLines(to, warn = FALSE, encoding = "UTF-8")
      fixed <- gsub("../../../../assets/", "../../assets/", text, fixed = TRUE)
      if (!identical(text, fixed)) writeLines(fixed, to, useBytes = TRUE)
    }
  }

  message("Posted ", paste(class, collapse = ", "), ":\n",
          paste0("  ", to_move, collapse = "\n"),
          "\n\nNext, make the slide PDFs: make_pdfs(",
          paste(deparse(class), collapse = ""), ")")
  invisible(to_move)
}


# Make PDFs of the slides that are on the site.
#
#   make_pdfs("w1d1")                  # one class
#   make_pdfs()                        # any posted deck whose PDF is missing
#                                      # or older than its slides
#   make_pdfs("w1d1", dry_run = TRUE)  # list the decks without making PDFs
#
# Renders each deck, then runs decktape on it. The PDF is saved next to the
# deck in lessons/, and its links turn on the next time the site is rendered.
# A PDF doesn't update when the slides change, so run this again after edits.

make_pdfs <- function(class = NULL, dry_run = FALSE) {

  old <- setwd(here::here())
  on.exit(setwd(old))

  # Every posted deck (R/Quarto files that make slides, not other pages)
  decks <- list.files("lessons", pattern = "\\.qmd$", recursive = TRUE,
                      full.names = TRUE)
  decks <- decks[vapply(decks, function(f) {
    any(grepl("revealjs", readLines(f, warn = FALSE, encoding = "UTF-8")))
  }, logical(1))]

  if (is.null(class)) {
    # Out-of-date decks only
    pdfs  <- sub("\\.qmd$", ".pdf", decks)
    stale <- !file.exists(pdfs) | file.mtime(pdfs) < file.mtime(decks)
    decks <- decks[stale]
  } else {
    # Decks listed in the schedule or on the Key Info page for these classes
    schedule <- read.csv("schedule_data.csv", colClasses = "character",
                         na.strings = "", encoding = "UTF-8")
    bad <- setdiff(class, schedule$date_var)
    if (length(bad) > 0) {
      stop("Not in schedule_data.csv: ", paste(bad, collapse = ", "),
           ". Use names like \"w1d1\".", call. = FALSE)
    }
    rows   <- schedule[schedule$date_var %in% class, ]
    wanted <- rows$slides_qmd[!is.na(rows$slides_qmd)]
    pages  <- unique(rows$key_info[!is.na(rows$key_info)])
    for (page in pages[file.exists(pages)]) {
      text   <- readLines(page, warn = FALSE, encoding = "UTF-8")
      wanted <- c(wanted, unlist(regmatches(
        text, gregexpr("(?<=\\]\\(/)lessons/[^)#]+\\.qmd", text, perl = TRUE))))
    }
    wanted <- unique(wanted)
    not_posted <- wanted[!file.exists(wanted)]
    if (length(not_posted) > 0) {
      stop("Not on the site yet, so run post_class() first:\n",
           paste0("  ", not_posted, collapse = "\n"), call. = FALSE)
    }
    decks <- intersect(wanted, decks)
  }

  if (length(decks) == 0) {
    message("No PDFs to make.")
    return(invisible(character()))
  }
  if (dry_run) {
    message("Would make PDFs of:\n", paste0("  ", decks, collapse = "\n"))
    return(invisible(decks))
  }

  # RStudio doesn't always see programs that the Terminal does, so also ask
  # the login shell where they are
  find_program <- function(name) {
    path <- Sys.which(name)[[1]]
    if (path == "") {
      shell <- Sys.getenv("SHELL", "/bin/zsh")
      out   <- suppressWarnings(system2(
        shell, c("-ilc", shQuote(paste("command -v", name))),
        stdout = TRUE, stderr = FALSE))
      out  <- out[file.exists(out)]
      path <- if (length(out) > 0) out[length(out)] else ""
    }
    if (path == "") stop("Can't find ", name, ".", call. = FALSE)
    # decktape needs node, which is installed in the same folder
    Sys.setenv(PATH = paste(dirname(path), Sys.getenv("PATH"),
                            sep = .Platform$path.sep))
    path
  }
  old_path <- Sys.getenv("PATH")
  on.exit(Sys.setenv(PATH = old_path), add = TRUE)
  quarto   <- find_program("quarto")
  decktape <- find_program("decktape")

  made   <- character()
  failed <- character()
  for (deck in decks) {
    message("\n", deck)
    html <- file.path("_site", sub("\\.qmd$", ".html", deck))
    pdf  <- sub("\\.qmd$", ".pdf", deck)
    tmp  <- tempfile(fileext = ".pdf")

    ok <- system2(quarto, c("render", shQuote(deck), "--quiet")) == 0 &&
      system2(decktape, c("reveal", shQuote(html), shQuote(tmp))) == 0 &&
      file.exists(tmp)

    # Replace the old PDF only once the new one is finished
    if (ok && file.copy(tmp, pdf, overwrite = TRUE)) {
      made <- c(made, pdf)
    } else {
      failed <- c(failed, deck)
    }
  }

  if (length(made) > 0) {
    message("\nMade:\n",
            paste0("  ", made, " (", round(file.size(made) / 1e6, 1), " MB)",
                   collapse = "\n"),
            "\n\nNext, in the Terminal: rm -rf _site && quarto publish gh-pages")
  }
  if (length(failed) > 0) {
    warning("No new PDF for:\n", paste0("  ", failed, collapse = "\n"),
            "\nSee the messages above.", call. = FALSE)
  }
  invisible(made)
}
