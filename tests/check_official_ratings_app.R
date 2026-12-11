stopifnot(all(vapply(c("shiny","dplyr","tidyr","ggplot2","jsonlite","sp"),
                     requireNamespace, quietly = TRUE, FUN.VALUE = logical(1))))
app <- normalizePath("app")
stage <- tempfile()
dir.create(stage)
dir.create(file.path(stage, "data"))
stopifnot(all(file.copy(file.path(app, c("app.R", "R", "www")), stage, recursive = TRUE)))
inputs <- list.files(file.path(app, "data"), full.names = TRUE)
inputs <- inputs[!dir.exists(inputs) & !grepl("^school_official_ratings", basename(inputs))]
stopifnot(all(file.copy(inputs, file.path(stage, "data"))))
base <- shiny::as.shiny.appobj(stage)
stopifnot(!grepl("official_rating_year", as.character(base$httpHandler(
  list(PATH_INFO = "/"))$content), fixed = TRUE))
schools <- read.csv(file.path(app,"data","schools.csv"), colClasses = "character")
school <- schools$school_id[1]
division <- schools$division_id[1]
writeLines(c("school_id,year,rating,score", paste(school, "2025,On Track,84", sep = ","),
             paste(school, "2026,Meets Expectations,89", sep = ",")),
           file.path(stage, "data", "school_official_ratings.csv"))
with_data <- shiny::as.shiny.appobj(stage)
stopifnot(grepl("official_rating_year", as.character(with_data$httpHandler(
  list(PATH_INFO = "/"))$content), fixed = TRUE))
shiny::testServer(with_data, {
  session$setInputs(year = "2026", category = "test", official_rating_year = "2025")
  selected_division_id(division)
  selected_school_id(school)
  session$flushReact()
  stopifnot(grepl("On Track", output$official_rating_detail$html, fixed = TRUE),
            grepl("84 points", output$official_rating_detail$html, fixed = TRUE),
            identical(input$year, "2026"))
  session$setInputs(official_rating_year = "2026")
  stopifnot(grepl("Meets Expectations", output$official_rating_detail$html, fixed = TRUE))
  selected_school_id(NULL)
  session$flushReact()
  stopifnot(grepl("school-level", output$official_rating_detail$html, fixed = TRUE))
})
# Use the committed VDOE snapshot as well as the synthetic guard checks.
official_path <- file.path(app, "data", "school_official_ratings.csv")
stopifnot(file.exists(official_path),
          file.copy(official_path, file.path(stage, "data"), overwrite = TRUE))
real_data <- shiny::as.shiny.appobj(stage)
shiny::testServer(real_data, {
  session$setInputs(year = "2026", category = "test", official_rating_year = "2025")
  selected_division_id("5103300")
  selected_school_id("510330001349") # Wasena Elementary
  session$flushReact()
  stopifnot(grepl("94.1 points", output$official_rating_detail$html, fixed = TRUE),
            grepl("Distinguished", output$official_rating_detail$html, fixed = TRUE),
            grepl("75183", output$official_rating_detail$html, fixed = TRUE))
  session$setInputs(official_rating_year = "2026")
  stopifnot(grepl("97.28 points", output$official_rating_detail$html, fixed = TRUE),
            grepl("Distinguished", output$official_rating_detail$html, fixed = TRUE),
            grepl("85426", output$official_rating_detail$html, fixed = TRUE),
            identical(input$year, "2026"))
  selected_division_id("5100060")
  selected_school_id(schools$school_id[schools$school_name == "Tangier Combined"][[1L]])
  session$flushReact()
  stopifnot(grepl("Too Small", output$official_rating_detail$html, fixed = TRUE),
            grepl("Not reported", output$official_rating_detail$html, fixed = TRUE))
})
unlink(stage, recursive = TRUE)
cat("Shiny app smoke check passed with fixtures, the official snapshot, and the no-data application\n")
