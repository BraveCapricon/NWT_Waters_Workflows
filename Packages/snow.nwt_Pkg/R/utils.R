#' Pipe operator
#'
#' See \code{magrittr::\link[magrittr:pipe]{\%>\%}} for details.
#'
#' @name %>%
#' @rdname pipe
#' @keywords internal
#' @export
#' @importFrom magrittr %>%
#' @usage lhs \%>\% rhs
NULL

#' Negated value matching
#'
#' The opposite of `%in%`.
#'
#' @name not_in
#' @aliases %!in%
#'
#' @param x Values to be matched.
#' @param table Values to be matched against.
#' @return Logical vector, TRUE where `x` is NOT in `table`.
#' @examples
#' c("A", "Y") %!in% c("Y", "HS")
#' @export
`%!in%` <- function(x, table) !(x %in% table)
