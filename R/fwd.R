# fwd.R - Forecasting the future
# FLasher/R/fwd.R

# Copyright European Union, 2016
# Author: Iago Mosqueira (EC JRC) <iago.mosqueira@ec.europa.eu>
#
# Distributed under the terms of the European Union Public Licence (EUPL) V.1.1.

#' Method for running fishery projections
#'
#' `fwd()` projects a stock, or a set of biological populations and the
#' fisheries that exploit them, forward in time so that the targets set in a
#' [fwdControl()] object are met. For every timestep the solver finds the
#' fishing effort of each fishery (or the equivalent F multiplier, if `object`
#' is an `FLStock`) that hits those targets.
#'
#' @details
#' A projection is run on either an [FLCore::FLStock] (single stock, single
#' fishery) or on [FLCore::FLBiol]s and [FLFishery::FLFishery]s
#' (mixed-fisheries projections).
#'
#' The projection is controlled by a [fwdControl()] object, which defines what
#' is to be hit (catch, fbar, ssb, effort, ...), when, and by which fishery,
#' catch or biol. Targets can be absolute or relative to a previous year, and
#' can carry minimum and maximum bounds. See [fwdControl()] for the full list of
#' target quantities and columns. An `FLStock` can also be projected without a
#' `fwdControl`, by passing named `FLQuant` targets (e.g. `catch=`) instead.
#'
#' ## Methods
#'
#' * `fwd(FLStock, missing, fwdControl)`: single-stock projection. `sr` is
#'   required.
#' * `fwd(FLStock, missing, missing)`: as above, but targets are given as named
#'   `FLQuant`s in `...`, which are converted to a `fwdControl`. If no target is
#'   given at all, the stock numbers are moved forward one year (survivors of
#'   the final year plus recruitment from `sr`) and the object returned is
#'   windowed to `minyear + 1` to `maxyear + 1`, with only `stock.n` updated.
#'   In this case `sr` can also be a numeric, `FLPar` or `FLQuant`.
#' * `fwd(FLStockR, ...)`: calls the `FLStock` method on the object coerced to
#'   `FLStock`, using the stock-recruitment relationship stored in its `sr` slot
#'   unless `sr` is given.
#' * `fwd(FLBiols, FLFisheries, fwdControl)`: the core method, to which all
#'   others delegate.
#' * `fwd(FLBiols, FLFishery, fwdControl)`, `fwd(FLBiol, FLFisheries,
#'   fwdControl)` and `fwd(FLBiol, FLFishery, fwdControl)`: convenience wrappers
#'   that coerce their inputs to `FLBiols` and/or `FLFisheries` and call the
#'   core method.
#' * `fwd(FLBiol, FLFishery, missing)`: as above, with targets given as named
#'   `FLQuant`s in `...`.
#'
#' For more details and examples, see the vignettes in the package and the
#' tutorial at
#' <http://www.flrproject.org/doc/Forecasting_on_the_Medium_Term_for_advice_using_FLasher.html>.
#'
#' @section Behaviour worth knowing:
#'
#' * **Required inputs.** Projection stops with an error if there are `NA`s in
#'   the `m`, `mat` or `wt` slots of an `FLBiol`, or in `landings.n`,
#'   `landings.wt`, `discards.n`, `discards.wt` or `catch.sel` of an `FLCatch`,
#'   in the control years. For an `FLStock`, `m`, `stock.n` and `stock.wt` must
#'   be present in the timestep preceding the first one in the control, and
#'   `discards.n` and `discards.wt` in all projection years (set them to zero if
#'   there are no discards).
#' * **Recruitment.** If the parameters of the stock-recruitment relationship
#'   have a `year` dimension they must cover all control years and, when the
#'   biology extends beyond the last control year, the year after it.
#'   `deviances` must cover all control years.
#' * **Seasons and areas.** All biols and fisheries must have the same number of
#'   seasons, and only a single area is currently supported.
#' * **Zero targets.** Zero-valued targets are replaced by
#'   `sqrt(.Machine$double.eps)`. If all targets are zero and all are of type
#'   `fbar`, `catch` or `effort`, `effort_max` is set to zero.
#' * **Iterations.** Iterations in which every target is `NA` are not run. Their
#'   stock numbers in the control years are set to 1e-8 and their effort,
#'   `landings.n` and `discards.n` to `NA`.
#' * **Age 0.** If the youngest age is 0, natural mortality at age 0 is reduced,
#'   in the copy passed to the solver, by the settlement fraction
#'   (`range(biol, "settle")`) or, if that is `NA`, by `spwn`.
#' * **Failed targets.** The solver does not stop when a target cannot be met.
#'   Unsolved targets are only reported, as a warning, if `verbose=TRUE`;
#'   otherwise check the `flag` element of the output (1 means solved). A
#'   warning is always issued if the effort limit set by `effort_max` is
#'   reached.
#'
#' @param object The object to project: an `FLStock`, `FLStockR`, `FLBiol` or
#'   `FLBiols`. It must already contain the years to be projected.
#' @param fishery An `FLFishery` or `FLFisheries` if `object` is an `FLBiol(s)`.
#'   Not used with `FLStock` and `FLStockR`. A target called `f` is matched by R
#'   to this argument and rejected with an error; name F targets `fbar`.
#' @param control A [fwdControl()] object defining the targets.
#' @param effort_max Maximum effort allowed in each fishery, as a multiplier of
#'   the highest effort (across iterations) in the year before the first year in
#'   `control`. A single value or one value per fishery. The default is
#'   `rep(100, length(fishery))`.
#'   methods, which do not accept it.
#' @param maxF Maximum fishing mortality (Fbar over `minfbar` to `maxfbar`)
#'   allowed in each timestep. Used only by the `FLStock` methods, as an upper
#'   bound on timesteps whose target is not `f` or `fbar`. A single numeric
#'   value, or `NULL` to impose no limit.
#' @param deviances Multiplicative deviances on recruitment (a value of 1 means
#'   no deviance), as an `FLQuant` for `FLStock` and `FLBiol`, or a named
#'   `FLQuants` for `FLBiols`, whose names must match those of `object`. The
#'   default is 1 for all years. `NA`s are set to 1.
#' @param residuals **Deprecated**, old name of `deviances`.
#' @param sr Stock-recruitment relationship, for `FLStock` (required) and
#'   `FLStockR` (default `sr(object)`). One of a `predictModel`, an `FLSR`, an
#'   `FLBRP`, a `list` with elements `model` (a character, or a formula) and
#'   `params`, or an `FLQuant` of recruitment values, which are then used as
#'   given.
#' @param verbose Logical. If `TRUE`, warn about targets the solver could not
#'   meet, giving the control rows and iterations affected. Defaults
#'   to `FALSE`.
#' @param ... Additional arguments. For `FLStock` methods without a `control`,
#'   named `FLQuant` targets, such as `fbar=` or `catch=`. For the
#'   `FLBiol(s)`/`FLFishery(ies)` wrappers and `FLStockR`, passed to the method
#'   they call.
#'
#' @return
#' * `FLStock` and `FLStockR` methods: an `FLStock` with landings, discards,
#'   catch (all with their `.n` and `.wt`), `stock.n`, `stock` and `harvest`
#'   updated in the projection years.
#' * `fwd(FLBiols, FLFisheries, fwdControl)` and
#'   `fwd(FLBiols, FLFishery, fwdControl)`: a list with elements `biols`
#'   (`FLBiols`), `fisheries` (`FLFisheries`, or a single `FLFishery` for the
#'   second method), `control` (the `fwdControl` as used by the solver, with
#'   years converted to positions and iterations with all-`NA` targets dropped)
#'   and `flag` (solver return codes, 1 meaning the target was solved).
#' * `fwd(FLBiol, FLFisheries, fwdControl)`: a list with elements `biol` and
#'   `fisheries`.
#' * `fwd(FLBiol, FLFishery, ...)`: a list with elements `biol` and `fishery`.
#'
#' @name fwd
#' @rdname fwd-methods
#' @aliases fwd,FLBiols,FLFisheries,fwdControl-method
#'
#' @author The FLR Team
#' @seealso [fwdControl()], [FLCore::FLStock], [FLCore::FLBiol],
#'   [FLFishery::FLFishery]
#' @keywords methods

# fwd(FLBiols, FLFisheries, fwdControl) {{{

setMethod("fwd", signature(object="FLBiols", fishery="FLFisheries", 
  control="fwdControl"),
    function(object, fishery, control, effort_max=rep(100, length(fishery)),
      deviances=residuals, residuals=lapply(lapply(object, spwn),
      "[<-", value=1), verbose=FALSE) {

  # CHECK valid fwdControl
  if(!validObject(control))
    stop("control object is not valid, please check")

  # CHECK length and names of biols and deviances
  if(!identical(names(object), names(deviances)))
    stop("Names of biols and deviances must match exactly")

  # CONTROL years
  cyrs <- unique(control$year)

  # TODO CHECK iters biols, fisheries, control
  if(any(sapply(deviances, function(x) any(!cyrs %in% dimnames(x)$year))))
    stop("years in 'deviances' do not include all years in 'control'")
  
  # TODO years
  # CHECK for NAs in biol & cyears: m, wt, mat
  for(ob in names(object)) {
    objectnas <- findNAs(object[[ob]][, ac(cyrs)], c("m", "mat", "wt"))
    if(!is.null(objectnas))
      stop(paste0("NAs found in FLBiol '", ob, "', slot(s): "), objectnas)
  }

  # CHECK for NAs in fisheries: landings.n, landings.wt, discards.n, discards.wt
  for(fi in names(fishery)) {
    for(ca in names(fishery[[fi]])) {
      objectnas <- findNAs(fishery[[fi]][[ca]][, ac(cyrs)],
      c("landings.n", "landings.wt", "discards.n", "discards.wt", "catch.sel"))
    if(!is.null(objectnas))
      stop(paste0("NAs found in FLCatch '", ca, "', FLFishery '", fi, "', slot(s): ", paste(objectnas, collapse= ", ")))
    }
  }
  # bnas <- unlist(lapply(object, verify,
  #   m=~!is.na(m), n=~!is.na(n), wt=~!is.na(wt), report=FALSE))
 
  # if(!all(bnas))
  #   stop("NAs present in the 'm', 'n' or 'wt' slots. Check object using verify()")  

  # CHECK years and dimensions match
  dib <- do.call(rbind, lapply(object, function(x) as.data.frame(dims(x))))
  dif <- do.call(rbind, lapply(fishery,
    function(x) data.frame(dims(effort(x))[c("season", "area")])))
  dnb <- dimnames(n(object[[1]]))

  # CHECK srparams years match control years

  ysrp <- unlist(lapply(object, function(x) {
                          
    # GET rec@params dimnames
    spdn <- dimnames(params(sr(x)))$year
    # IF 'year' in dimnames
    if(!is.null(spdn)){
      
      # CHECK control years are covered 
      # If final projection year is not final year of biol, then fwd projects
      # the biol in the final+1 control year
      # e.g. if there is room to update biol in final control year +1
      if (max(cyrs) < max(as.numeric(dimnames(x@n)$year))){
        cyrs <- c(cyrs, max(cyrs) + 1)
      }
      allyrs <- all(cyrs %in% as.numeric(spdn))

      # CHECK all params in the control years are not NA
      nayrs <- TRUE
      # DEBUG year with units, seasons
#      if(allyrs){
#          nayrs <- all(!is.na(rec(x, "params")[,ac(cyrs)]))
#      }
      return(nayrs & allyrs)
    }
    else
      TRUE
  }))

  if(!all(ysrp))
    stop("'years' specified in params(rec) do not match those in control or are NA (note that the 'final control year + 1' is projected if there is room)")
  
  # ERROR if seasons are different in FLBiols or FLFisheries
  if(!all(c(dib$season, dif$season) == dib$season[1]))
    stop("All FLBiol and FLFishery objects must have the same number of seasons")

  # ERRORif multiple areas
  if(max(dib$area) > 1 | max(dif$area > 1))
    stop("fwd() cannot deal (yet) with multiple areas")

  # FIND iters with no NAs in target
  idn <- !c(unlist(apply(is.na(control@iters), 3,
    function(x) any(rowSums(x) == 3))))

  # STOP if all iters have NAs in target
  if(all(!idn))
    stop("all target iter contain only NA.")

  # CONVERT biols to list(list(object, name, params, deviances, mult)), no NAs
  biolscpp <- lapply(object, function(x) as(iter(x, idn), "list"))

  # CORRECT srparams order, to match R functions
  biolscpp <- lapply(biolscpp, function(x) {
    tryCatch({

      # GET names from function$logl
      fnms <- names(formals(do.call(x[[1]]@srmodel, list())$logl))
      pnms <- dimnames(x[[1]]@srparams)$params

      # GET reordering vector, model params first, in logl order
      ids <- match(fnms, pnms)
      ids <- ids[!is.na(ids)]

      # FIND extra params to keep, and put them last (even if also in logl)
      kid <- which(pnms %in% "ratio")
      ids <- c(setdiff(ids, kid), kid)

      # REORDER @srparams, unless nothing matched
      if(length(ids) > 0)
        x[[1]]@srparams <- x[[1]]@srparams[ids]

      return(x)
      # IF error keep going without reordering
    }, error = function(e) {
      return(x)
    })
  })

  # SUBSET idn on deviances
  deviances <- iter(FLQuants(deviances), idn)

  # deviances must be same dim 2-5 as the biol
  
  # ADD deviances
  for(i in names(biolscpp)) {
    bdnms <- dimnames(n(biolscpp[[i]][["biol"]]))
    year_range <- range(as.numeric(bdnms$year)) 
    # Need a window equivalent for year and season
    deviances[[i]] <- window(deviances[[i]], start=year_range[1],
      end=year_range[2])
    # No NAs
    deviances[[i]][is.na(deviances[[i]])] <- 1
    # EXTEND to units if needed
    deviances[[i]] <- expand(deviances[[i]],
      unit=dimnames(biolscpp[[i]]$biol)$unit)
    biolscpp[[i]][["srr_deviances"]] <- deviances[[i]]
  }
  
  # CREATE FCB, if missing and possible
  if(dim(control@FCB)[1] == 1 & all(is.na(control@FCB)))
    control@FCB <- fcb2int(guessfcb(object, fishery), object, fishery)

  # TODO: CHECK FCB exists, else stop()

  # PARSE control
  trg <- target(control)

  # CHECK F targets have min/maxAge
  if(any(is.na(trg[trg$quant %in% c("f", "fbar"), c("minAge", "maxAge")])))
    stop("minAge and maxAge are needed in control for an 'f' or 'fbar' target.")

  # CONVERT NA and 0 (< sqrt(.Machine$double.eps)) targets to 1e-6
  t0s <- !is.na(iters(control)[, "value",]) &
    iters(control)[, "value",] < .Machine$double.eps

  # CHECK effort_max length
  if(!length(effort_max) %in% c(1, length(fishery)))
    stop("'effort_max' must have length 1 or one value per fishery (",
      length(fishery), ")")

  # SET effort_max to zero if all catch/fbar targets are zero
  if(all(t0s) & all(control$quant %in% c("fbar", "catch", "effort"))) {
    effort_max <- 0
  } else {
    iters(control)[,"value",][t0s] <- sqrt(.Machine$double.eps)
  }

  # CONVERT to numeric 'season', 'area', 'unit'
  if (!is.numeric(trg$season))
    trg[,"season"] <- as.integer(match(trg[,"season"], dnb[["season"]]))
  if (!is.numeric(trg$unit))
    trg[,"unit"] <- as.integer(match(trg[,"unit"], dnb[["unit"]]))
  if (!is.numeric(trg$area))
    trg[,"area"] <- as.integer(match(trg[,"area"], dnb[["area"]]))
  
  # CHECK fcb combinations by quant
  tfcb <- trg[,c("quant", "fishery", "catch", "biol")]
  tfcb[,-1] <- !is.na(tfcb[,-1])
  idx <- merge(tfcb, .vfcb)
  if(nrow(idx) != nrow(tfcb))
    stop("Misspecified target(s)")

  # ENSURE F,C,B cols are lists
  fcbcols <- c("biol", "fishery", "catch", "relBiol", "relFishery", "relCatch")
  for (i in fcbcols){
      trg <- do.call("$<-", list(trg, i, as.list(do.call("$", list(trg, i)))))
  }

  # Turn F, C and B names in control columns to integer positions
  trg <- match_posns_names(trg, names(object), lapply(fishery, names))

  # quiet R CMD check about no visible binding for global variable
  year <- relYear <- NULL
  # CONVERT 'years' and 'relYear' to position indices
  mny <- min(dib[,"minyear"]) - 1
  trg <- transform(trg, year=year - mny)
  trg <- transform(trg, relYear=relYear - mny)

  # Check relative columns make sense
  # If you have any of relFishery, relCatch or reBiol, you have must have
  # relYear in any row with at least 1 relBiol that is not NA
  relBiol <- unlist(lapply(trg$relBiol, function(x) any(!is.na(x))))
  relFishery <- unlist(lapply(trg$relFishery, function(x) any(!is.na(x)))) 
  relCatch <- unlist(lapply(trg$relCatch, function(x) any(!is.na(x)))) 
  relYear <- !is.na(trg$relYear)
  relSeason <- !is.na(trg$relSeason)

  # Check if we if have any relYears AND it is an annual model
  # If so, check relSeason is NA or 1

  annual_model <- dim(n(object[[1]]))[4] == 1
  
  if (any(relYear) & annual_model) {
    # If relSeason is not NA or 1 throw an error
    if (!all(trg$relSeason[relYear] %in% c(NA, 1))){
      stop("With an annual model, if you have a relative target,
        relSeason must be set to 1 or NA")
    }
    # If relYear is present and relSeason is NA, set to 1
    trg$relSeason[!relSeason & relYear] <- 1
  }
  # Update this
  relSeason <- !is.na(trg$relSeason)

  # If relYear must have relSeason and vice versa
  if (any(relYear != relSeason)){
    stop("If you have a relYear you must also have a relSeason, and viceversa")
  }

  # if relYear, must have relFishery or relBiol, or (relCatch and relFishery)
  if(any(relYear != (relFishery | relBiol | (relCatch & relFishery)))){
    stop("If relYear set must also set a relBiol or relFishery or (FLFishery and relCatch), and vice versa")
  }

  # CORRECT age 0 M if spwn > 0
  for(i in names(biolscpp)) {

    if(dims(object[[i]])$min == 0) {

      # APPLY settlement timing reduction in M from range$settle ...
      if(!is.na(range(object[[i]], 'settle'))) {
        m(biolscpp[[i]]$biol)[1,] <- m(object[[i]])[1,] * 
          (1 - range(object[[i]], 'settle'))
      # ... or m.spwn
      } else {
        m(biolscpp[[i]]$biol)[1,] <- m(object[[i]])[1,] * (1 - spwn(object[[i]]))
      }
    }
  }

  # REPLACE target
  target(control) <- trg

  # If order is not specified, attempt to sort it out
  if(!(any(colnames(control@target) %in% "order"))){
      control <- add_target_order(control)
  }

  # FIX empty character slots
  if(length(fishery@desc) == 0)
    fishery@desc <- character(1)
  if(length(object@desc) == 0)
    object@desc <- character(1)

  # SUBSET fishery & control TODO iter(fwdControl)<-
  control@iters <- control@iters[,,idn, drop=FALSE]
  
  # SUBSET fishery, new object TODO iter(FLFishery)<-
  rfishery <- lapply(fishery, iter, idn)

  # CHANGE zero or negative effort to small value
  rfishery <- lapply(rfishery, function(x){
    x@effort[x@effort <= 0] <- sqrt(.Machine$double.eps)
    # SET effort to solve as total effort
    x@effort  <- x@effort * x@capacity
    x@capacity[]  <- 1
    return(x)
  })

  # CALCULATE max(effort) per fishery, using 1st year - 1, or 1e-8
  effscale <- unname(unlist(lapply(rfishery, function(x)
    max(c(x@effort[, min(control$year) - 1], 1e-8)))))

  # CALL operatingModelRun
  # TODO: PASS to C++ only projection years of rfishery and biolscpp
  out <- operatingModelRun(rfishery, biolscpp, control,
    effort_max = c(effort_max * effscale), effort_mult_initial = 1.0,
    indep_min = sqrt(.Machine$double.xmin), indep_max = 1e12, nr_iters = 50)

    # WARN of unsolved targets
    if(verbose) {
      unsolved <- out$solver_codes != 1
    
      if(isTRUE(any(unsolved, na.rm=TRUE))) {
        ids <- which(unsolved, arr.ind=TRUE)
        warning(sum(unsolved, na.rm=TRUE), " target(s) not solved, rows: ",
          paste(unique(ids[, "row"]), collapse=", "), ", iters: ",
          paste(which(idn)[unique(ids[, "col"])], collapse=", "),
          ". See 'flag' in the output.", call.=FALSE)
      }
    }

  # STRUCTURE of out
  #
  # out
  # |- om
  # |  |- biols
  # |  |  |- B: FLBiolcpp
  # |  |  |  \- @n
  # |  |  \- [...]
  # |  |- fisheries
  # |  |  |- F: FLFisherycpp
  # |  |  |  |- @effort
  # |  |  |  |- @capacity
  # |  |  |  \- [[C]]
  # |  |  |     |- @landings.n
  # |  |  |     \- @discards.n
  # |  |  \- [...]
  # |  \- ctrl
  # \- solver_codes: data.frame (timestep x iters)

  # UPDATE object w/ new biolscpp@n
  for(i in names(object)) {
    n(object[[i]])[,ac(cyrs),,,,idn] <- out$om$biols[[i]]@n[,ac(cyrs),,,,]
    # DEBUG SET NAs as 1
    n(object[[i]])[,ac(cyrs),,,,idn][is.na(n(object[[i]])[,ac(cyrs),,,,idn])] <- 1
    # SET n on not-run iters, on cyrs, as 1e-8
    if(any(!idn)) {
      n(object[[i]])[,ac(cyrs),,,,!idn] <- 1e-8
    }
  }
  
  # UPDATE fisheries
  for(i in names(fishery)) {
    
    fsh <- fishery[[i]]

    # PROPAGATE effort
    if(dim(fsh@effort)[6] != dim(effort(out$om$fisheries[[i]]))[6])
      fsh@effort <- propagate(fsh@effort, length(idn))
    
    # UPDATE effort scaled by capacity
    fsh@effort[,ac(cyrs),,,, idn] <-
      effort(out$om$fisheries[[i]])[, ac(cyrs)] /
      iter(fsh@capacity[,ac(cyrs),,,,], idn)
    
    # SET not-run iters, on cyrs, as NA
    if(any(!idn))
      fsh@effort[,ac(cyrs),,,,!idn] <- NA
    
    for(j in names(fsh)) {
      
      # UPDATE catches
      for(sl in c("landings.n", "discards.n")) {
        if(dim(slot(fsh[[j]], sl))[6] != dim(slot(out$om$fisheries[[i]][[j]], sl))[6])
        slot(fsh[[j]], sl) <- propagate(slot(fsh[[j]], sl), length(idn))
        slot(fsh[[j]], sl)[,ac(cyrs),,,,idn] <-
          slot(out$om$fisheries[[i]][[j]], sl)[,ac(cyrs),,,,]
      # SET landings.n and discards.n of not-run iters, on cyrs, as NA
        if(any(!idn))
          slot(fsh[[j]], sl)[,ac(cyrs),,,,!idn] <- NA
      }
    }
    fishery[[i]] <- fsh
  }

  # RETURN list(object, fishery, control)
  out <- list(biols=object, fisheries=fishery, flag=out$solver_codes)

  # WARNING for effort_max
  if(any(mapply(function(x, y) max(x@effort[, ac(cyrs)], na.rm=TRUE) > y,
    x=fishery, y=c(effort_max * effscale), SIMPLIFY=TRUE)))
    warning("Maximum effort limit reached in one or more fisheries")

  return(out)
  }

) # }}}

# fwd(FLBiols, FLFishery, fwdControl) {{{
#' @rdname fwd-methods
setMethod("fwd", signature(object="FLBiols", fishery="FLFishery",
  control="fwdControl"),
  
  function(object, fishery, control, ...) {
    res <- fwd(object=object, fishery=FLFisheries(F=fishery),
      control=control, ...)
    res$fisheries <- res$fisheries[[1]]
    return(res)
  }
) # }}}

# fwd(FLBiol, FLFisheries, fwdControl) {{{
#' @rdname fwd-methods
setMethod("fwd", signature(object="FLBiol", fishery="FLFisheries",
  control="fwdControl"),
  
  function(object, fishery, control, deviances="missing", ...) {
    
    # FIND biol name
    fcb <- FCB(control)
    if(!all(is.na(fcb)))
      idx <- fcb[,"C"][fcb[, "B"] == 1][1]
    else
      idx <- 1
    nms <- names(fishery[[1]])[idx]

    # NAME biols
    object <- FLBiols(B=object)
    names(object) <- nms
    
    # NAME deviances
    if(!missing(deviances)) {
      deviances <- FLQuants(D=deviances)
      names(deviances) <- nms
      res <- fwd(object=object, fishery=fishery, control=control,
        deviances=deviances, ...)
    } else {
      res <- fwd(object=object, fishery=fishery, control=control, ...)
    }

    return(list(biol=res$biols[[1]], fisheries=res$fisheries,
      flag=res$flag))
  }
) # }}}

# fwd(FLBiol, FLFishery, fwdControl) {{{
#' @rdname fwd-methods
#' @aliases fwd,FLBiol,FLFishery,fwdControl-method

setMethod("fwd", signature(object="FLBiol", fishery="FLFishery",
  control="fwdControl"),
  
  function(object, fishery, control, deviances=residuals,
    residuals=spwn(object) %=% 1, ...) {

    # COERCE to FLBiols and FLFisheries
    Bs <- FLBiols(B=object)
    Fs <- FLFisheries(F=fishery)
    Fs@desc <- "F"

    # SET @FCB
    control@FCB <- matrix(1, ncol=3, nrow=1, dimnames=list(1, c("F", "C", "B")))
    
    # TODO SET @target[fcb] if missing
    # control@target[c("fishery", "catch", "biol")]
    # control@target[c("fishery", "catch", "biol")] <- rep(c(NA, NA, 1),
    #  each=dim(control@target)[1])

    # RUN
    out <- fwd(Bs, Fs, control, deviances=FLQuants(B=deviances), ...)

    # PARSE output
    Bo <- out$biols[[1]]
    Fc <- out$fisheries[[1]]

    return(list(biol=Bo, fishery=Fc, flag=out$flag))
  }
) # }}}

# fwd(FLBiol, FLFishery, missing) {{{

#' @rdname fwd-methods
#' @aliases fwd,FLBiol,FLFishery,missing-method
setMethod("fwd", signature(object="FLBiol", fishery="FLFishery",
  control="missing"),
  function(object, fishery, ..., effort_max=100, deviances=residuals,
    residuals=spwn(object) %=% 1, verbose=FALSE) {
    
    # PARSE ...
    args <- list(...)
    
    # Does ... exist?
    if(length(args) < 1)
      stop("No fwdControl provided and no FLQuant targets given, cannot do anything!")
    
    # NAMES in qlevels?
    nms <- names(args)

    if(is.null(nms) || any(nms == "") || any(!nms %in% .qlevels))
      stop(paste0("Names of input FLQuant(s) are not allowed targets: ",
        paste(.qlevels, collapse=", ")))

    # COERCE to FLQuants
    args <- FLQuants(args)

    # CONVERT to fwdControl
    control <- as(args, "fwdControl")

    # CALL fwd
    out <- fwd(object, fishery, control=control, deviances=deviances,
      effort_max=effort_max, verbose=verbose)

    return(out)
  }
) # }}}

# fwd(FLStock, missing, fwdControl) {{{

#' @rdname fwd-methods
#' @aliases fwd,FLStock,missing,fwdControl-method
#' @examples
#' data(ple4)
#'
#' # FIT a Beverton-Holt stock-recruitment relationship
#' srr <- fmle(as.FLSR(ple4, model=bevholt))
#'
#' # EXTEND the stock by 3 years, with biology and selectivity from the last 3
#' fut <- stf(ple4, nyears=3, wts.nyears=3)
#'
#' # PROJECT at a constant Fbar of 0.2
#' ctrl <- fwdControl(year=2018:2020, quant="fbar", value=0.2)
#' proj <- fwd(fut, control=ctrl, sr=srr)
#'
#' # PROJECT with a fixed catch, capping Fbar at 1
#' ctrl <- fwdControl(year=2018:2020, quant="catch", value=100000)
#' proj <- fwd(fut, control=ctrl, sr=srr, maxF=1)
#'
#' # HINDCAST with past rec and fbar
#' hind_f <- fwd(ple4, sr=rec(ple4)[, ac(1980:2017)],
#'   control=fwdControl(year=1980:2017, value=fbar(ple4)[, ac(1980:2017)],
#'   quant="fbar"))
#' plot(FLStocks(PLE=ple4, FWD=hind_f))

setMethod("fwd", signature(object="FLStock", fishery="missing",
  control="fwdControl"),
  function(object, control, sr, maxF=4, deviances=residuals,
    residuals=rec(object) %=% 1, ...) {  

    # COMPUTE first year and season in control
    fy <- which(ac(control$year[1]) == dimnames(m(object))$year)
    fs <- which(ac(control$season[1]) == dimnames(m(object))$season)

    # FIND OUT starting time step
    if(fs == 1) {
      fy <- fy - 1
    } else {
      fs <- fs - 1
    }

    # CHECK for NAs in stock: m, stock.n, stock.wt in first year and season
    snas <- verify(object[,fy,,fs], rules=NULL, report=FALSE,
      m=~!is.na(m), stock.n=~!is.na(stock.n), stock.wt=~!is.na(stock.wt))

    if(!all(snas))
      stop(paste("NAs present in the 'm', 'stock.n' or 'stock.wt' slots,
        year:", fy, ", season:", fs))

    # DEAL with iters
    its <- max(dims(object)$iter, dim(iters(control))[3])
    if(its > 1) {
      object <- propagate(object, its)
    }

    # PROJECTION years
    miny <- min(control@target$year)
    maxy <- max(control@target$year)
    pyrs <- as.character(seq(miny, maxy))

    # CHECK for missing discards ratio info
    dnas <- verify(object[,pyrs,,], report=FALSE,
      rules=list(discards.n=~!is.na(discards.n),
        discards.wt=~!is.na(discards.wt)))

    if(!all(dnas))
      stop(paste("NAs present in the 'discards.n' or 'discards.wt' slots in
        projection years. Cannot compute discards ratio. Set to 0 if none exist."))

    # COERCE to FLBiols
    B <- as(object, "FLBiol")

    # PARSE sr and ADD to B
    # predictModel
    if(is(sr, "predictModel")) {
      rec(B) <- sr
    # FLQuant
    } else if(is(sr, "FLQuant")){
      rec(B) <- predictModel(model=rec~a, params=FLPar(c(sr),
        dimnames=list(params="a", year=dimnames(sr)$year,
          unit=dimnames(sr)$unit, iter=dimnames(sr)$iter)))
    # FLSR
    } else if(is(sr, "FLSR")){
      rec(B) <- predictModel(model=model(sr), params=params(sr))
    # FLBRP
    } else if(is(sr, "FLBRP")) {
      B@rec@model <- model(sr)
      B@rec@params <- params(sr)
    # list(model, params)
    } else if(is(sr, "list")) {
      if(is(sr$model, "character")) {
        B@rec@model <- do.call(sr$model, list())[["model"]]
      } else if(is(sr$model, "formula")) {
        B@rec@model <- sr$model
      }
      B@rec@params <- sr$params
    }

    Bs <- FLBiols(B=B)
    
    # COERCE to FLFisheries
    F <- as(object, 'FLFishery')

    # ADD matching names
    name(F) <- "F"
    names(F) <- "B"

    # CREATE fisheries
    Fs <- FLFisheries(F=F)
    Fs@desc <- "F"

    # SET @FCB as c(1,1,1)
    control@FCB <- matrix(1, ncol=3, nrow=1, dimnames=list(1, c("F", "C", "B")))

    # SET @target[fcb] as biol 1
    brow <- !control@target$quant %in% c("effort", "revenue")
    control@target[brow, c("fishery", "catch", "biol")] <-
      rep(c(NA, NA, 1), each=sum(brow))
    
    # EXCEPT for effort and revenue, fishery 1
    if(sum(!brow) > 0) {
      control@target[!brow, c("fishery", "catch", "biol")] <-
        rep(c(1, NA, NA), each=sum(!brow))
    }
    
    # FLAG fbar target timesteps
    id <- target(control)[, c("quant", "year", "season")]
    idx <- id$quant %in% c("f", "fbar")

    # APPLY if any non-fbar
    if(any(!idx) & !is.null(maxF)) {

      if(!is.numeric(maxF) | length(maxF) > 1)
        stop("maxF must be a single numeric value")

      # CREATE data.frame for idx rows + min, max, quant, biol
      
      maxFd <- cbind(id[!idx, c("year", "season")],
        data.frame(quant="fbar", min=0, max=maxF, biol=1))

      maxFc <- fwdControl(maxFd)

      # MERGE controls' target ...
      target <- rbind(control@target, maxFc@target)

      # AND iters
      diters <- c(dim(target)[1], 3, dim(control@iters)[3])
      iters <- array(NA, dim=diters, dimnames=list(
        row=seq(diters[1]), val=c("min", "value", "max"),
        iter=seq(diters[3])))
      dlim <- dim(control@iters)[1]
      iters[seq(1, dlim) ,,] <- control@iters
      iters[seq(dlim + 1, diters[1]),,] <- maxFc@iters

      # ASSIGN new target & iters
      control@target <- target
      control@iters <- iters
    }

    # CHECK targets that require minAge and maxAge to be set
    # IF minAge and maxAge are NA and target is one of them, then range(min, max)
    
    # Fbar and F
    age_range_targets <- c("f", "fbar")

    control@target[,"minAge"] <- ifelse(
      is.na(control@target[,"minAge"]) &
        (control@target[,"quant"] %in% age_range_targets),
        range(object, "minfbar"), control@target[,"minAge"])

    control@target[,"maxAge"] <- ifelse(
      is.na(control@target[,"maxAge"]) &
        (control@target[,"quant"] %in% age_range_targets),
        range(object, "maxfbar"), control@target[,"maxAge"])

    # CHECK relBiol or relFishery if relYear
    if (any(!is.na(control@target$relYear))) {
      
      # BIOL target
      control@target[!control@target$quant %in% c("effort","revenue") & 
        !is.na(control@target$relYear), "relBiol"] <- 1

      control@target[!control@target$quant %in% c("effort","revenue") & 
        !is.na(control@target$relYear), c("relMinAge", "relMaxAge")] <- 
      control@target[!control@target$quant %in% c("effort","revenue") & 
        !is.na(control@target$relYear), c("minAge", "maxAge")] 

      # FISHERY target
      control@target[control@target$quant %in% c("effort","revenue") & 
        !is.na(control@target$relYear), "relFishery"] <- 1
    }

    control <- add_target_order_fls(control)
    
    # RUN
    out <- fwd(Bs, Fs, control, deviances=FLQuants(B=deviances), ...)
    
    # PARSE output
    Fc <- out$fisheries[[1]][[1]]
    Bo <- out$biols[[1]]
    eff <- out$fisheries[[1]]@effort

    # RETURN one more year if ssb_flash and  *.spwn == 0
    if(any(control[control$year == maxy,]$quant == "ssb_flash") &
      sum(spwn(Bo)[,ac(maxy)]) == 0) {
      maxy <- min(maxy + 1, dims(Bo)$maxyear)
      pyrs <- as.character(seq(miny, maxy))
    }
 
    # landings
    object@landings[,pyrs] <- landings(Fc)[,pyrs]
    # landings.n
    object@landings.n[,pyrs] <- Fc@landings.n[,pyrs]
    # landings.wt
    object@landings.wt[,pyrs] <- Fc@landings.wt[,pyrs]
    # discards
    object@discards[,pyrs] <- discards(Fc)[,pyrs]
    # discards.n
    object@discards.n[,pyrs] <- Fc@discards.n[,pyrs]
    # discards.wt
    object@discards.wt[,pyrs] <- Fc@discards.wt[,pyrs]
    # catch
    object@catch[,pyrs] <- catch(Fc)[,pyrs]
    # catch.n
    object@catch.n[,pyrs] <- catch.n(Fc)[,pyrs]
    # catch.wt
    object@catch.wt[,pyrs] <- catch.wt(Fc)[,pyrs]

    # stock.n
    object@stock.n[,pyrs] <- Bo@n[,pyrs]
    # stock
    object@stock <- quantSums(object@stock.n * object@stock.wt)

    # harvest (f / hr)
    if(units(object@harvest) == "f") {
      object@harvest[, pyrs] <- calc_F(Fc, Bo, eff)[, pyrs]
    } else if (units(object@harvest) == "hr") {
      object@harvest[, pyrs] <- 
        (object@catch.n[,pyrs] * object@catch.wt[,pyrs]) /
        (object@stock.n[,pyrs] * object@stock.wt[,pyrs])
    }

    # TODO: SLIM object for slots with no iters in input

    return(object)
  }
) # }}}

# fwd(FLStock, missing, missing) {{{

#' @rdname fwd-methods
#' @aliases fwd,FLStock,missing,missing-method
#' @examples
#' # HINDCAST with past rec and catch, targets given as named FLQuants
#' hind_c <- fwd(ple4, sr=rec(ple4)[, ac(1980:2017)],
#'   catch=catch(ple4)[, ac(1980:2017)])

setMethod("fwd", signature(object="FLStock", fishery="missing", control="missing"),
  function(object, sr, maxF=4, deviances=residuals,
    residuals=rec(object) %=% 1, ..., verbose=FALSE) {  
    
    # PARSE ...
    args <- list(...)

    # ERROR for ctrl
    if("ctrl" %in% names(args))
      stop("Did you mean to give me a fwdControl object? Use 'control=' instead.")

    if (length(args) == 0) {
      
      dms <- dims(object)
      res <- window(object, start=dms$minyear + 1, end=dms$maxyear + 1)
    
      # ADD plusgroup
      stock.n(res)[ac(dms$max),] <-
        quantSums(stock.n(object)[ac(seq(dms$max - 1, dms$max)),] *
          exp(-z(object)[ac(seq(dms$max - 1, dms$max)),]))
    
      # MOVE other ages
      stock.n(res)[ac(seq(dms$min + 1, dms$max - 1)), ] <-
        stock.n(object)[ac(seq(dms$min, dms$max - 2)), ] *
          exp(-z(object)[ac(seq(dms$min, dms$max - 2)), ])

      # GET rec
      if(any(is(sr) %in% c("numeric", "FLPar", "FLQuant"))) {
        stock.n(res)[1, ] <- c(sr)[1]
      } else {
        fvars <- all.vars(model(sr)[[length(model(sr))]])
        funs <- fvars[!fvars %in% dimnames(params(sr))$params]
        pargs <- lapply(setNames(nm=funs), do.call, args=list(object))
      
        stock.n(res)[1, ] <- do.call("predict",
          c(list(object=as(sr, "predictModel")), pargs))
      }
      return(res)
    }
    
    # NAMES in qlevels?
    if(any(!names(args) %in% .qlevels))
      stop(paste0("Names of input FLQuant(s) do not match current allowed targets: ", paste(.qlevels, collapse=", ")))

    args <- FLQuants(args)

    # COERCE to fwdControl
    control <- as(args, "fwdControl")
    
    return(fwd(object=object, control=control, deviances=deviances, sr=sr, maxF=maxF, verbose=verbose))
  }
) # }}}

# fwd(FLStock, FLQuant, missing): friendly error {{{

#' @rdname fwd-methods
#' @aliases fwd,FLStock,FLQuant,missing-method
setMethod("fwd", signature(object="FLStock", fishery="FLQuant", control="missing"),
  function(object, fishery, control, ...) {
    stop("An FLQuant was matched to 'fishery', which is not used with an ",
      "FLStock. If you passed a target called 'f', name it 'fbar'. Targets ",
      "must be named, e.g. fbar=, catch=.", call.=FALSE)
  }
) # }}}

# fwd(FLStockR) {{{

#' @rdname fwd-methods
#' @aliases fwd,FLStockR,missing,missing-method
setMethod("fwd", signature(object="FLStockR", fishery="missing", control="missing"),
  function(object, sr=sr(object), ...) {  
    fwd(as(object, 'FLStock'), sr=sr, ...)
  }
)

#' @rdname fwd-methods
#' @aliases fwd,FLStockR,missing,fwdControl-method
setMethod("fwd", signature(object="FLStockR", fishery="missing", control="fwdControl"),
  function(object, control, sr=sr(object), ...) { 
    fwd(as(object, 'FLStock'), sr=sr, control=control, ...)
  }
)

# }}}
