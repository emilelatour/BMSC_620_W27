# Course calendar: the single source of truth for every date on the site.
# schedule.qmd, homework.qmd, and exams.qmd all read from this file.
# Variables that are NA show up as "TBA" on the site.

library(lubridate)

# ---- Term settings -----------------------------------------------------------

term_start <- ymd("2027-01-04")  # Monday of week 1 (term ends Fri 3/19/2027)
n_weeks    <- 11

# Homework is due this many days after the Monday of its week
# (5 = Saturday, 6 = Sunday). The homework page reads the weekday from here.
hw_due_offset <- days(6)

# ---- Class meetings ----------------------------------------------------------
# Creates w1d1, w1d2, ..., w11d2 (d1 = Monday, d2 = Wednesday)

for (w in seq_len(n_weeks)) {
  monday <- term_start + weeks(w - 1)
  assign(paste0("w", w, "d1"), monday)
  assign(paste0("w", w, "d2"), monday + days(2))
}

# No-class days
mlk_day       <- ymd("2027-01-18")
presidents_day <- ymd("2027-02-15")

# ---- Homework due dates ------------------------------------------------------
# Week each assignment is due (draft W27 plan). HW 2 waits until both EDA
# lessons (08a, 08b) are done; nothing is due during the midterm window or final week.
# Creates hw0, ..., hw8.

hw_due_week <- c(1, 2, 4, 5, 6, 7, 8, 9, 10)  # HW 0-8

for (h in 0:8) {
  assign(paste0("hw", h), term_start + weeks(hw_due_week[h + 1] - 1) + hw_due_offset)
}

# Override: HW 5 is due Tuesday of week 7 (after Presidents Day, before the
# midterm opens) so its solutions are out before the exam window.
hw5 <- term_start + weeks(6) + days(1)

# ---- Exams -------------------------------------------------------------------

# Draft: midterm opens after the review on Wed of week 7, closes Mon of week 8;
# final opens after the review on Mon of week 11, closes Fri of week 11.
midterm_open <- w7d2
midterm_due  <- w8d1
final_open   <- w11d1
final_due    <- w11d1 + days(4)

# ---- Helper ------------------------------------------------------------------
# Format a date for display, or "TBA" if it hasn't been set yet.

fmt_date <- function(x, fmt = "%a, %m/%d") {
  if (length(x) == 0 || is.na(x)) return("TBA")
  format(x, fmt)
}


# ---- Date for Post-class survey ----------------------------------------------

# for_svy <- tibble::tribble(
#   ~week, ~day, ~class_vars,
#      1L,   1L,      "w1d1",
#      1L,   2L,      "w1d2",
#      2L,   1L,      "w2d1",
#      2L,   2L,      "w2d2",
#      3L,   1L,      "w3d1",
#      3L,   2L,      "w3d2",
#      4L,   1L,      "w4d1",
#      4L,   2L,      "w4d2",
#      5L,   1L,      "w5d1",
#      5L,   2L,      "w5d2",
#      6L,   1L,      "w6d1",
#      6L,   2L,      "w6d2",
#      7L,   1L,      "w7d1",
#      7L,   2L,      "w7d2",
#      8L,   1L,      "w8d1",
#      8L,   2L,      "w8d2",
#      9L,   1L,      "w9d1",
#      9L,   2L,      "w9d2",
#     10L,   1L,     "w10d1",
#     10L,   2L,     "w10d2",
#     11L,   1L,     "w11d1",
#     11L,   2L,     "w11d2"
#   )
# 
# for_svy |> 
#   dplyr::mutate(class_date = purrr::map_vec(.x = class_vars, 
#                                     .f = \(x) get(x, envir = .GlobalEnv))) |> 
#   dplyr::filter(!(class_date %in% mlk_day | class_date %in% presidents_day)) |> 
#   dplyr::mutate(date_fmt = purrr::map_chr(.x = class_date, 
#                                           .f = \(x) fmt_date(x, fmt = "%a %b %d")))

