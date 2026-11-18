#' nwtclimate: Stitched and Merged Climate Dataset for the Northwest Territories
#'
#' The typical workflow is:
#'
#' 1. [update()] - append the most recent ECCC data to the master file.
#' 2. [filter()] - remove known bad data for specific stations.
#' 3. [stitch()] - extend each community's record backwards using backup stations.
#' 4. [nt_merge()] - gap-fill each community's record using backup stations,
#'    then split the result into one file per site with [split_sites()].
#'
#' Station priority for each community is defined in the internal objects
#' `locations` and `df_locations` (see `R/dependencies_data.R`).
#'
#' @keywords internal
"_PACKAGE"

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
#' @param lhs A value or the magrittr placeholder.
#' @param rhs A function call using the magrittr semantics.
#' @return The result of calling `rhs(lhs)`.
NULL

# Negated %in% operator (internal helper)
`%!in%` <- Negate(`%in%`)
