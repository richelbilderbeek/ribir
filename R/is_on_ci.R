#' Determines if the environment is GitHub Actions
#' @return TRUE if run on GitHub Actions, FALSE otherwise
#' @author Richèl J.C. Bilderbeek
#' @export
is_on_github_actions <- function() {
  Sys.getenv("GITHUB_ACTIONS") != ""
}

#' Determines if the environment is a continuous integration service
#' @return TRUE if run on a continuous integration service, FALSE otherwise
#' @author Richèl J.C. Bilderbeek
#' @export
is_on_ci <- function() {
  is_on_github_actions()
}
