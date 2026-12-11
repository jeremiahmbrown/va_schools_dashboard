source("app/R/official_ratings.R")

fixture <- tempfile()
dir.create(fixture)
path <- file.path(fixture, "school_official_ratings.csv")
stopifnot(is.null(load_official_ratings(fixture, "001")))
valid <- c("school_id,year,rating,score",
           "001,2025,On Track,83.4",
           "001,2026,Approaching Expectations,83.4",
           "002,2026,New School,")
writeLines(valid, path)
ratings <- load_official_ratings(fixture, c("001", "002"))
stopifnot(identical(official_rating_selection(ratings, "001", 2025L)$rating, "On Track"),
          identical(official_rating_selection(ratings, "001", 2026L)$rating, "Approaching Expectations"),
          is.na(official_rating_selection(ratings, "002", 2026L)$score),
          nrow(official_rating_selection(ratings, "002", 2025L)) == 0L,
          is.null(official_rating_selection(ratings, NULL, 2025L)))

for (bad in list(c(valid, tail(valid, 1L)),
                 sub("On Track", "Meets Expectations", valid),
                 sub("002", "003", valid),
                 sub("83.4", "NaN", valid, fixed = TRUE),
                 valid[1:2])) {
  writeLines(bad, path)
  stopifnot(inherits(try(load_official_ratings(fixture, c("001", "002")), silent = TRUE),
                     "try-error"))
}

if (requireNamespace("shiny", quietly = TRUE)) {
  source("app/R/dashboard_ui.R")
  tab <- as.character(official_ratings_tab(ratings))
  stopifnot(grepl("SPSF school year", tab, fixed = TRUE),
            grepl("2024–25", tab, fixed = TRUE),
            grepl("2025–26", tab, fixed = TRUE))
  detail <- function(school, division, year) {
    as.character(official_rating_detail(ratings, school, division, year))
  }
  stopifnot(grepl("83.4 points", detail("001", "01", 2025L), fixed = TRUE),
            grepl("Approaching Expectations", detail("001", "01", 2026L), fixed = TRUE),
            grepl("Not reported", detail("002", "01", 2026L), fixed = TRUE),
            grepl("No matched official rating", detail("002", "01", 2025L), fixed = TRUE),
            grepl("SPSF ratings are school-level", detail(NULL, "01", 2025L), fixed = TRUE))
  cat("Official rating Shiny panels passed\n")
}
unlink(fixture, recursive = TRUE)
cat("Official rating snapshot checks passed\n")
