#' Start Qualia
#'
#' Opens Qualia in the browser. Projects are saved in a `qualia-saves`
#' folder inside the current working folder.
#' @param ... Passed to [shiny::runApp()], e.g. `port`.
#' @export
run <- function(...) {
  old <- options(qualia.home = getwd())
  on.exit(options(old))
  shiny::runApp(system.file("app", package = "qualia"), ...)
}
