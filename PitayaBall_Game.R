# Launcher for the PitayaBall Shiny game.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
if (length(file_arg)) {
  script_path <- normalizePath(sub("^--file=", "", file_arg[[1]]), mustWork = TRUE)
  app_dir <- dirname(script_path)
} else {
  app_dir <- normalizePath(getwd(), mustWork = TRUE)
}

if (!requireNamespace("shiny", quietly = TRUE)) {
  stop("Install the required packages first: install.packages(c('shiny', 'readxl'))")
}
shiny::runApp(app_dir = app_dir, launch.browser = TRUE)
