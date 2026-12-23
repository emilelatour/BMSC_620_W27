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
  files <- unlist(rows[c("key_info", "slides_qmd", "slides_pdf", "code_along")])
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
          "\n\nNext, in the Terminal: rm -rf _site && quarto publish gh-pages")
  invisible(to_move)
}
