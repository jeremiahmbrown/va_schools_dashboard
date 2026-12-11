# The SPSF is categorical and school-level. Keep it out of the map's
# numeric metric/percentile pipeline and do not average it into division scores.

load_official_ratings <- function(data_dir, school_ids) {
  path <- file.path(data_dir, "school_official_ratings.csv")
  if (!file.exists(path)) return(NULL)
  ratings <- read.csv(path, colClasses = "character", na.strings = c("", "NA"))
  expected <- c("school_id", "year", "rating", "score")
  if (!identical(names(ratings), expected) || nrow(ratings) == 0L ||
      anyNA(ratings[c("school_id", "year", "rating")]) ||
      !setequal(ratings$year, c("2025", "2026")) ||
      anyDuplicated(ratings[c("school_id", "year")]) ||
      !all(ratings$school_id %in% school_ids)) {
    stop("Invalid school or year in official rating snapshot")
  }
  rating_levels <- list(
    `2025` = c("Distinguished", "On Track", "Off Track", "Needs Intensive Support"),
    `2026` = c("Distinguished", "Meets Expectations", "Approaching Expectations",
               "Needs Intensive Support")
  )
  no_rating <- c("New School", "Not Rated", "Insufficient Data", "Too Small")
  valid <- vapply(seq_len(nrow(ratings)), function(i) {
    ratings$rating[i] %in% c(rating_levels[[ratings$year[i]]], no_rating)
  }, logical(1))
  score <- suppressWarnings(as.numeric(ratings$score))
  if (!all(valid) ||
      any(!is.na(ratings$score) & (!is.finite(score) | score < 0))) {
    stop("Invalid category or score in official rating snapshot")
  }
  ratings$year <- as.integer(ratings$year)
  ratings$score <- score
  ratings
}

official_rating_selection <- function(ratings, school_id, year) {
  if (is.null(ratings) || is.null(school_id) || length(year) != 1L || is.na(year)) {
    return(NULL)
  }
  ratings[ratings$school_id == school_id & ratings$year == year, , drop = FALSE]
}

official_ratings_tab <- function(ratings) {
  years <- sort(unique(ratings$year), decreasing = TRUE)
  shiny::tabPanel(
    "Official ratings", value = "official_ratings",
    shiny::selectInput("official_rating_year", "SPSF school year",
                       choices = data_year_choices(years), selected = max(years)),
    shiny::uiOutput("official_rating_detail"),
    shiny::tags$p(class = "detail-footnote",
      "These are state School Performance and Support Framework (SPSF) results, not SOL pass rates or accreditation designations. Virginia changed how it measures growth and renamed two categories for 2025–26. Treat the two years as separate releases, not a like-for-like trend.")
  )
}

official_rating_detail <- function(ratings, school_id, division_id, year) {
  row <- official_rating_selection(ratings, school_id, year)
  # State workbooks archived by the Library of Virginia. The original URLs
  # are recorded alongside the file hashes in the snapshot provenance.
  archive <- "https://wayback.archive-it.org/335/"
  doc <- "https://www.doe.virginia.gov/home/showpublisheddocument/"
  source_url <- switch(as.character(year),
    `2025` = paste0(archive, "20261125184758id_/", doc, "75183/639148764129530000"),
    `2026` = paste0(archive, "20261126041058id_/", doc, "85426/639269010139700000"))
  tags <- shiny::tags
  if (is.null(row)) {
    text <- if (is.null(division_id)) "Select a school to see its official rating." else
      "SPSF ratings are school-level. Select a school in this division to see its rating."
    return(tags$p(class = "intro-copy", text))
  }
  if (nrow(row) == 0L) {
    return(tags$p(class = "intro-copy", "No matched official rating for this school and year."))
  }
  shiny::tagList(
    tags$div(class = "metric-hero",
      tags$div(class = "metric-hero-grid",
        tags$div(class = "metric-hero-item",
          tags$span(class = "metric-label", "Official state category"),
          tags$strong(row$rating[[1L]])),
        tags$div(class = "metric-hero-item",
          tags$span(class = "metric-label", "Official score"),
          tags$strong(if (is.na(row$score[[1L]])) "Not reported" else
            paste(format(row$score[[1L]], trim = TRUE, scientific = FALSE), "points"))))),
    tags$p(class = "detail-footnote",
      tags$a("Download the archived VDOE workbook", href = source_url, target = "_blank",
             rel = "noopener noreferrer"))
  )
}
