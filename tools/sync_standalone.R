# Write the standalone app files (inst/shiny/*_standalone.R, used by app.R on
# shinyapps.io) from the package sources, so that both stay identical.
# Run from the package root: Rscript tools/sync_standalone.R
sync_one <- function(src, dest, header) {
  x <- readLines(src)
  body_start <- which(!grepl("^#'", x))[1]
  writeLines(c(header, x[body_start:length(x)]), dest)
}
sync_one("R/server.R", "inst/shiny/server_standalone.R", "# Server function for StepReg Shiny Application")
sync_one("R/ui.R", "inst/shiny/ui_standalone.R", "# UI function for StepReg Shiny Application")
## utils.R holds only roxygen comments besides the functions: copied as is
file.copy("R/utils.R", "inst/shiny/utils_standalone.R", overwrite = TRUE)
