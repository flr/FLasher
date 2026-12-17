# cfwd.R - Fast fwd for simple fbar targets on FLStock only.
# FLasher/R/cfwd.R

# Copyright Iago MOSQUEIRA (WMR), 2021
# Author: Iago MOSQUEIRA (WMR) <iago.mosqueira@wur.nl>
#
# Distributed under the terms of the EUPL-1.2


#' Catch-based forward projection
#'
#' Project an FLStock object forward in time using specified catch targets
#' and a stock-recruitment relationship. Recruitment is calculated from
#' spawning stock biomass in the preceding year, while fishing mortality
#' is adjusted to achieve the specified catches.
#'
#' [cfwd()] provides a simplified alternative to [fwd()] for projections
#' with annual catch targets. It projects stock numbers, fishing mortality,
#' catches and associated stock quantities.
#'
#' @param object An object to project forward.
#' @param fisheries Additional fisheries information. The availability
#'   and interpretation of this argument depend on the method.
#' @param ... Additional arguments passed to methods.
#'
#' @return An object of the same class as \code{object}, with projected
#'   quantities.
#'
#' @rdname cfwd
#' @seealso [fwd()]
setGeneric("cfwd", function(object, fisheries, ...) standardGeneric("cfwd"))

# cfwd (FLStock) {{{ 

#' Catch-based forward projection of an FLStock
#'
#' Project an FLStock object forward using annual catch targets and a
#' stock-recruitment relationship.
#'
#' @param sr Stock-recruitment relationship used to calculate recruitment.
#'   Can be supplied as a \code{predictModel}, \code{FLSR} or \code{FLQuant}.
#'   An FLQuant is interpreted as a recruitment time series.
#' @param catch Catch targets for the projection years, supplied either
#'   as an FLQuant or as an fwdControl object. When supplied as an
#'   fwdControl, only one annual catch target per year is supported.
#'   Minimum and maximum constraints and other target quantities are
#'   not supported.
#' @param control Alternative argument name for \code{catch}.
#'
#' @details
#' Catch targets can be supplied as an FLQuant or an fwdControl object.
#' In the latter case, target values are converted to an FLQuant using
#' the target years and iterations. Only annual catch targets are
#' supported, with a single target per year and no minimum or maximum
#' constraints. More complex projection controls should be handled
#' using [fwd()].

#' @param deviances Multiplicative recruitment deviances applied to
#'   predicted recruitment. Defaults to one in all years.
#'
#' @details
#' The projection starts from the year preceding the first specified
#' catch target. Fishing mortality is initially calculated from the
#' first catch target and subsequently adjusted to achieve the
#' specified catches in each projection year.
#'
#' Recruitment is calculated using the supplied stock-recruitment
#' relationship and spawning stock biomass in the preceding year,
#' multiplied by the corresponding recruitment deviance.
#'
#' Numbers-at-age are projected using natural and fishing mortality.
#' Survivors in the oldest age class are accumulated in the plus group.
#'
#' The method updates stock numbers, harvest, stock biomass,
#' catch numbers, landings, discards, catch weights and total catch
#' in the returned FLStock object.
#'
#' Catch targets must be supplied as an FLQuant. Although the method
#' contains preliminary checks for fwdControl objects, these are not
#' converted into the FLQuant representation required by the projection
#' calculations. For projections using fwdControl, use [fwd()] instead.
#'
#' @return An FLStock object containing the projected stock and catch
#'   quantities.
#'
#' @examples
#' data(ple4)
#'
#' # Define stock-recruitment relationship
#' sr <- predictModel(
#'   model = bevholt,
#'   params = FLPar(a = 140.4e4, b = 1.448e5)
#' )
#'
#' # Project using catch targets
#' crun <- cfwd(
#'   ple4,
#'   catch = catch(ple4)[, -1],
#'   sr = sr
#' )
#'
#' # Compare with fwd()
#' frun <- fwd(
#'   ple4,
#'   control = as(
#'     FLQuants(catch = catch(ple4)[, -1]),
#'     "fwdControl"
#'   ),
#'   sr = sr
#' )
#'
#' plot(FLStocks(cfwd = crun, fwd = frun))
#'
#' @seealso [fwd()]
#' @rdname cfwd

setMethod("cfwd", signature(object="FLStock", fisheries="missing"),
  function(object, sr, catch=control, control=catch, deviances="missing") {
    
    # DIMS
    dm <- dim(object)
    na <- dm[1]
    dmnsr <- dimnames(sr)

    # EXTRACT slots
    naa <- stock.n(object)
    maa <- m(object)
    hr <- fbar(object)
    sel <- catch.sel(object)

    # COERCE sr
    # FLQuant -> predictModel
    if(is(sr, "FLQuant")) {
    sr <- predictModel(model=rec~a, params=
      FLPar(c(sr), dimnames=list(params="a", year=dmnsr$year,
        iter=dmnsr$iter)))
    # FLSR -> predictModel
    } else if(is(sr, "FLSR")) {
      sr <- as(sr, "predictModel")
    }

    # DEVIANCES
    if(missing(deviances)) {
      deviances <- rec(object) %=% 1
    }

    # HANDLE fwdControl
    if(is(catch, "fwdControl")) {

      # CHECK single target per year
      if(length(catch$year) != length(unique(catch$year)))
        stop("cfwd() can only project with one target per year. ",
             "Try calling fwd().")

      # CHECK no min/max constraints
      if(any(is.na(iters(catch)[, "value", ])))
        stop("cfwd() only supports catch targets, not min/max constraints. ",
             "Try calling fwd().")

      # CHECK catch targets
      if(!all(catch$quant == "catch"))
        stop("cfwd() only supports catch targets. ",
             "Try calling fwd().")

      # COERCE to FLQuant
      faa <- fbar(object)
      catch <- faa[1, ac(catch$year)] %=% catch$value
    }
    
    # SET years as position
    yrs <- match(dimnames(catch)$year, dimnames(object)$year)
    y0 <- yrs[1] - 1
    naa[,yrs] <- NA

    # COMPUTE harvest rate in year 0
    hr[, y0] <- (catch[,1] / vb(object)[, y0])
    
    # COMPUTE SRP multiplier
    waa <- stock.wt(object)
    cwaa <- catch.wt(object)
    mat <- mat(object)
    msp <- m.spwn(object)
    hsp <- harvest.spwn(object)
    srp <- exp(- maa * msp) * waa * mat

    # LOOP over years (y is prev year)
    
    for (y in yrs - 1) {

      # rec  = srr(ssb) * deviances
      naa[1, y + 1] <- eval(sr@model[[3]],   
        c(as(sr@params, 'list'), list(
        # ssb = n * srp * (1 - hr * h.spwn)
        ssb=c(colSums(naa[, y] * srp[, y] *
        (1 - hr[, y] %*% hsp[, y] %*% sel[, y])))))) * c(deviances[, y + 1])

      # n_y+1 = n_y * exp(-m_y) * (1 - hr_y)
      naa[-1, y + 1] <- naa[-na, y] * exp(-maa[-na, y]) *
        (1 - hr[-na, y] %*% sel[-na, y])

      # PG
      naa[na, y + 1] <- naa[na, y + 1] +
        naa[na, y] * exp(- maa[na, y]) * (1 - hr[, y] %*% sel[na, y])

      # CALCULATE hr
      hr[, y + 1] <- catch[, y] / quantSums(naa[, y + 1] *
        waa[, y + 1] * sel[, y + 1])
      hr[, y + 1][hr[, y + 1] >=1] <- 0.999
    }

  # UPDATE stock.n & harvest

  stock.n(object) <- naa

  # TODO: RETURN F or HR
  if(units(harvest(object)) == "hr") {
    harvest(object) <- hr %*% sel
    units(harvest(object)) <- "hr"
  } else if(units(harvest(object)) == "f") {
    harvest(object) <- - log(1 - hr %*% sel)
    units(harvest(object)) <- "f"
  }
  
  # UPDATE stock, ...
  stock(object) <- computeStock(object)

  # catch.n, uses 0.5 * m
  catch.n(object)[, yrs] <- (naa * (hr %*% sel) /
    (0.5 * maa + (hr %*% sel)) * 
    (1 - exp(-(hr %*% sel) - 0.5 * maa)))[,yrs]

  # caa = naa * sel * hr * wt
  # catch.n(object)[, yrs] <- (naa * catch.sel(object) %*% hr)[, yrs]

  # landings.n from catch.n and ratio
  landings.n(object) <- catch.n(object) * (landings.n(object) / 
    (discards.n(object) + landings.n(object)))

  # discards
  discards.n(object) <- catch.n(object) - landings.n(object)

  # landings.n & discards.n to 0 if NA
  landings.n(object)[is.na(landings.n(object))] <- 0
  discards.n(object)[is.na(discards.n(object))] <- 0
  
  # catch.wt
  catch.wt(object) <- (landings.wt(object) * landings.n(object) + 
    discards.wt(object) * discards.n(object)) / catch.n(object)

  # catch
  catch(object) <- quantSums(catch.n(object) * catch.wt(object))

  return(object)
  }
)
# }}}
