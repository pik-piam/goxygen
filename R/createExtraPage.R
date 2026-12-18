#' createExtraPage
#'
#' Creates markdown code for an extra page from a supplied data list. An extra page
#' is used to bundle documentation from various modules in one page.
#'
#' @param data a list of data entries for the resulting markdown page. Following
#' entries can be provided:
#' \describe{
#'   \item{name}{Name of the extra page}
#'   \item{title}{Page title}
#'   \item{description}{General description}
#'   \item{source}{Where is the actual documentation located?}
#' }
#' @inheritParams createModulePage data docfolder
#' @return a character vector containing the produced markdown text
#' @author Falk Benke
#' @export

createExtraPage <- function(data, docfolder) {

  out <- NULL
  zz <- textConnection("out", open = "w", local = TRUE)

  if (!is.null(data$title)) .header(zz, paste0(data$title, " (", data$name, ")"), 1, id = data$name)

  .source(data$source, zz)

  .section(data$description, zz, "Description", 2)

  close(zz)

  return(out)
}
