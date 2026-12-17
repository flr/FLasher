# FLasher.R - Package help page
# FLasher/R/FLasher.R

# Copyright (c) WMR, 2026.
# Author: Iago MOSQUEIRA <iago.mosqueira@wur.nl>
#
# Distributed under the terms of the EUPL-1.2

#' Projection and Forecasting of Fish Stocks and Fisheries
#'
#' FLasher projects fish populations and fisheries under specified management
#' targets. It uses automatic differentiation to solve for fishing effort
#' levels that aim to achieve targets such as catches, abundances or fishing
#' mortalities.
#'
#' @section Projection workflow:
#'
#' Projections can be run on an `FLStock` for a single stock and fishery,
#' or on `FLBiol(s)` and `FLFishery(s)` objects for more complex, potentially
#' mixed-fishery projections. Future recruitment is specified using either a
#' stock-recruitment relationship or an `FLQuant` of recruitment values.
#'
#' - [FLCore::fwdWindow()] prepares objects for future projection.
#' - [fwdControl] specifies projection targets and limits, also accepted  as `FLQuant(s)`.
#' - [fwd] run the projection.
#' - [compare,FLStock,fwdControl-method] can be used to compare projection results with targets.
#'
#' @section Documentation:
#'
#' - See the [medium-term forecasting tutorial](https://flrproject.org/doc/Forecasting_on_the_Medium_Term_for_advice_using_FLasher.html).
#' - For analysis and inspection of the package internals you can use the [FLasher DeepWiki](https://deepwiki.com/flr/FLasher)
#' - Help pages available at [FLR Project](https://flrproject.org/doc/FLasher.html)
#' - Source code and issue tracking at [GitHub](https://github.com/flr/FLasher)
#'
#' @keywords internal
"_PACKAGE"
