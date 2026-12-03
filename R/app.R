#' Launch the abatement chart app
#'
#' @param path Optional `.dat` file to open on start. Files can also be uploaded
#'   in the app.
#' @param ... Passed to [shiny::runApp()].
#' @export
run_app <- function(path = NULL, ...) {
  if (!requireNamespace("shiny", quietly = TRUE)) {
    stop("The app needs the shiny package: install.packages('shiny')", call. = FALSE)
  }
  .check_loaded_version()
  options(gcamabatement.start_path = path)
  shiny::runApp(system.file("app", package = "gcamabatement"), ...)
}

# If the package was reinstalled while an older version was loaded, the app file
# on disk is new but the functions in memory are old, which fails with errors
# such as 'could not find function'. Stops with a clear message instead.
.check_loaded_version <- function() {
  path <- system.file(package = "gcamabatement")
  on_disk <- tryCatch(parseNamespaceFile(basename(path), dirname(path))$exports, error = function(e) character(0))
  missing <- setdiff(on_disk, getNamespaceExports("gcamabatement"))
  installed <- tryCatch(suppressWarnings(utils::packageDescription("gcamabatement", lib.loc = dirname(path))$Version),
                        error = function(e) NA_character_)
  loaded <- getNamespaceVersion("gcamabatement")
  if (length(missing) || (!is.na(installed) && !identical(unname(installed), unname(loaded)))) {
    stop("A newer gcamabatement was installed after this R session loaded the old one. ",
         "Restart R (in RStudio: Session > Restart R), then run library(gcamabatement) and run_app() again.",
         call. = FALSE)
  }
  invisible(TRUE)
}
