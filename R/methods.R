# methods.R - DESC
# FLasher/R/methods.R

# Copyright European Union, 2016
# Author: Iago Mosqueira (EC JRC) <iago.mosqueira@jrc.ec.europa.eu>
#
# Distributed under the terms of the European Union Public Licence (EUPL) V.1.1.

# show {{{
#' Show method for fwdControl
#'
#' More Gills Less Fishcakes
#' @param object A fwdControl
setMethod("show", signature("fwdControl"),
  function(object) {
    
    cat("An object of class \"fwdControl\"\n", sep="")

    # SHOW always year, min, value, max, quant
    # TODO ensure quant is in
    nms <- names(object@target)

    # FIND relevant cols (!unique)
    idx <- apply(object@target[,-c(1,2,15,16,17)], 2,
      function(x) length(unique(x))==1)
    idx2 <- apply(object@target[,c(15,16,17)], 2, function(x) all(is.na(x)))
    nms <- c(nms[c(1,2)], nms[-c(1,2)][!c(idx, idx2)])
    
    # SELECT cols
    df <- object@target[, nms]

    # SWAP median and mad from iters
    df[,c('min', 'value', 'max')] <- 
      apply(object@iters, 1:2, function(x)
        if(all(is.na(x)))
          sprintf("%s", "NA")
        else if(length(unique(x)) == 1)
          sprintf("%4.3f", x[1])
        else
          paste0(
            sprintf("%4.3f", median(x, na.rm=TRUE)), '(',
            sprintf("%4.3f", mad(x, na.rm=TRUE)), ')')
      )
    print(cbind(`(step)`=rownames(object@target), df), row.names=FALSE)
      
    if(dim(object@iters)[3] > 1) {
      cat("   iters: ", dim(object@iters)[3],"\n\n")
    }
  }
) # }}}

# [ {{{
#' Set and replacement accessors for fwdControl
#'
#' We're Pastie to be Grill You
#' @param x A fwdControl object
#' @param i Row of both target and iters
#' @param j Third dimenions of iters
#' @rdname fwdControl-accessors
setMethod("[", signature(x="fwdControl"),
  function(x, i, j) {

    # IF i is character, interpret as year
    if(is.character(i))
      i <- which(x@target$year == i)

    # 'i' applies to rows in both target and iters
    if(!missing(i)) {
      x@target <- x@target[i,,drop=FALSE]
      x@iters <- x@iters[i,,,drop=FALSE]
    }
    # 'j' applies only to 3rd dimension in iters
    if(!missing(j)) {
      x@iters <- x@iters[,,j,drop=FALSE]
    }

    return(x)
  }
) # }}}

# [<- {{{

# vector
#' Set and replacement accessors for fwdControl
#' @param k The replacement.
#' @param ... Some things.
#' @rdname fwdControl-accessors
setMethod("[<-", signature(x="fwdControl", value="vector"),
  function(x, i, j, k, ..., value) {
    
    arge <- lapply(as.list(dim(x@target)), seq)
    argi <- lapply(as.list(dim(x@iters)), seq)

    # i 
    if(!missing(i)) {
      arge[[1]] <- i
      argi[[1]] <- i
    }
    # j
    if(!missing(j)) {
      # ONLY one column
      if(length(j) > 1)
        stop("vector can only be assigned to a single column")
      arge[[2]] <- j
      if(any(j %in% c('min', 'value', 'max') | j %in% c(3:5))) {
        argi[[2]] <- j[j %in% c('min', 'value', 'max') | j %in% c(3:5)]
      }
    }
    # k
    if(!missing(k)) {
      argi[[3]] <- k
    }
    
    # if min, value or max changed
    if(any(j %in% c('min', 'value', 'max'))) {
      x@iters <- do.call('[<-', c(list(x@iters), argi, list(value=value)))
      x@target <- do.call('[<-', c(list(x@target), arge,
        list(value=mean(do.call('[', c(list(x@iters), argi)), na.rm=TRUE))))
    # other columns
    } else {
      x@target <- do.call('[<-', c(list(x@target), arge, list(value=value)))
    }

    return(x)
  }
)

#' @rdname fwdControl-accessors
setMethod("[<-", signature(x="fwdControl", value="ANY"),
  function(x, i, j, k, ..., value) {
    
    if(j == "biol") {
      if(missing(i)) {
        x@target$biol <- value
      } else {
        biol <- x@target$biol
        biol[i] <- value
        x@target$biol <- biol
      }
    }
    return(x)
  }
)

# }}}

# $ {{{
#' Set and replacement accessors for fwdControl
#' @param name Column name of target or value column of iters.
#' @rdname fwdControl-accessors
setMethod("$", signature(x="fwdControl"),
  function(x, name) {

    if(name %in% c("min", "value", "max")) {
      res <- x@iters[, name, ]
      return(c(res))
      # return(c(res[!is.na(c(res))]))
    }
    else
      return(x@target[,name])
  }
) # }}}

# $<- {{{
#' Set and replacement accessors for fwdControl
#' @param value Replacement value
#' @rdname fwdControl-accessors
setMethod("$<-", signature(x="fwdControl", value="vector"),
  function(x, name, value) {
    if(name %in% c("min", "value", "max"))
      x@iters[,name,] <- value
    else
      x@target[,name] <- value
    return(x)
  }
)

#' @rdname fwdControl-accessors
setMethod("$<-", signature(x="fwdControl", value="ANY"),
  function(x, name, value) {
    x@target <- do.call("$<-", list(x=x@target, name=name, value=value))
    return(x)
  }
) # }}}

# propagate {{{
#' Propagate the fwdControl
#'
#' Change the nuber of iterations in the iter slot of the fwdControl.
#' @param object A fwdControl object.
#' @param iter The number of iterations.
#' @param fill.iter Fill the new iters with original values (TRUE) or NA (FALSE)
setMethod("propagate", signature(object="fwdControl"),
  function(object, iter, fill.iter=TRUE) {

    nit <- dim(object@iters)[3]

    if(iter == nit)
      return(object)
    
    # Only extend if iter == 1
    if(nit > 1)
      stop("Can only propagate an object with a single 'iter'")

    its <- object@iters[, , rep(1, iter), drop=FALSE]
    dimnames(its)$iter <- seq(1, iter)

    if(!fill.iter)
      its[,,seq(2, iter)] <- NA

    object@iters <- its

    return(object)
  }
)# }}}

# summary {{{

#' summary method for fwdControl
#'
#' @name summary
#' @aliases summary,fwdControl-method
#' @docType methods
#' @section Generic function: summary(object)
#' @param object fwdControl object to show summary of
#' @examples
#' control <- fwdControl(data.frame(year=rep(2010:2015, each=2),
#'   quant=c("f", "catch"), min=c(rbind(NA, 20000)), max=c(rbind(NA, 30000)),
#'   value=c(rbind(seq(1, 1.3, length=6), NA))))
#'
#' summary(control)
setMethod("summary", signature(object="fwdControl"),
  function(object) {
  
    relc <- c("relYear", "relSeason", "relFishery", "relCatch", "relBiol")
    reli <- colSums(!is.na(object@target[,relc])) > 0

    # EXTRACT target columns
    tab <- object@target[, c("year", "fishery", "catch", "biol", "quant",
      relc[reli])]
    
    # WILL fishery, catch and biol be output?
    cnas <- apply(tab[,c("fishery", "catch", "biol")], 2,
      function(x) sum(is.na(x)))
    fcbd <- cnas == dim(tab)[1]
    
    # CONVERT NA to empty string
    tab[is.na(tab)] <- character(1)

    # CONVERT list columns to character
    tab <- data.frame(year=tab[,"year"], apply(tab[,-1], 2,
      function(x) unlist(lapply(x, paste, collapse=','))),
      stringsAsFactors=FALSE)

    # CONVERT factor to character
    tab$quant <- as.character(tab$quant)
    
    # FIND rows with ranges 
    idx <- !is.na(object@iters[, "min", 1])
    
    # DUPLICATE tab rows wth min/max
    ind <- rep(seq(1, nrow(tab)), times=as.integer(idx) + 1)
    tab <- tab[ind,]
  
    # EXTRACT iters, COMPACT if needed
    if(dim(object@iters)[3] > 1)
      tis <- apply(object@iters, 1:2, function(x)
        paste0(format(median(x), digits=3), "(", format(mad(x), digits=2), ")"))
    else
      tis <- apply(object@iters, 1:2, function(x)
        ifelse(is.na(x), "", as.character(format(x, digits=3))))
  
    # DUPLICATE tis rows with min/max
    tis <- tis[ind,]
  
    # FIND first row of duplicates
    min <- match(seq(1, length(idx))[idx], ind)
    # MOVE min and max to value
    tis[min, "value"] <- tis[min, "min"]
    tis[min + 1, "value"] <- tis[min + 1, "max"]

    # CREATE long table
    ltab <- cbind(tab, value=tis[,"value"], stringsAsFactors = FALSE)
  
    # add < / > to "quant"
    ltab[min, "quant"] <- paste(ltab[min, "quant"], ">")
    ltab[min + 1, "quant"] <- paste(ltab[min + 1, "quant"], "<")
 
    # PARSE rel*
    if(sum(reli) > 0) {

      # FIND rows with rel
      idx <- ltab[, relc[reli], drop=FALSE] != ""
    
      # HOW MANY repetitions?
      reps <- apply(idx, 1, sum)
    
      # DUPLICATE rel rows
      ind <- rep(seq(1, nrow(tab)), times=reps + 1)
      ltab <- ltab[ind,]
 
      # DUPLICATED rows     
      dup <- match(seq(1, length(reps))[reps>0], ind)

      for(i in seq(length(relc[reli]))) {
      
        # COPY rel* to value
        ltab[dup + i, "value"] <- ltab[dup + i, relc[reli][i]] 
        ltab[dup + i, "quant"] <- paste0("\U2514", "\U2500",
          tolower(sub("rel", "", relc[reli][i])))

        # DROP rel* columns
        ltab[, relc[reli][i]] <- list(NULL)
        }
    }

    # CREATE wide tab 
    wtab <- reshape(ltab, idvar=c("fishery", "catch", "biol", "quant"),
      timevar="year", direction="wide",
      varying=list(as.character(unique(tab$year))))
  
    rownames(wtab) <- NULL
  
    # CHANGE F, C, B names
    colnames(wtab)[1:3] <- c("F", "C", "B")

    # DROP F, C or B if nor used
    wtab <- wtab[, c(c(1:3)[!fcbd], seq(4, dim(wtab)[2]))]

    # DROP NA characters
    wtab[is.na(wtab)] <- character(1)
  
    # PRINT to screen
    cat("An object of class 'fwdControl' with:\n\n")
    print(wtab, row.names = F)
  
    invisible(wtab)
  }
) # }}}

# compare {{{

#' Compare the result of a `fwd()` run with the defined targets.
#'
#' A comparison between the objects or objects returned by `fwd()` and the
#' targets and limits set in the `fwdControl` object used to run, is returned
#' by this method. 
#'
#' A comparison is carried out for each row in a `fwdControl` object,
#' that is, for every target or limit.
#' A `data.frame` is returned with columns 'year', 'quant', 'season' and
#' 'unit' if relevant, and 'achieved'. The last is of class `logical` and will
#' have value `TRUE` if the target or limits have been achieved for every
#' iteration, and `FALSE` otherwise.
#' Values are compared using \code{\link[base]{all.equal}}.
#' @param result Object returned by the call to fwd()
#' @param target fwdControl object with required targets
#' @param simplify Return whole table or logical vector only, logical
#' @param tolerance numeric >= sqrt(.Machine$double.eps).  Differences smaller than `tolerance` are not reported.  The default value is `1e-7`.
#'
#' @return A table of comparisons, one for each target, of class data.frame.
#'
#' @rdname compare-methods
#'
#' @author Iago Mosqueira (WMR)
#' @keywords methods
#' @seealso \code{\link[base]{all.equal}}.
#' @md
#' @examples
#' data(ple4)
#' control <- fwdControl(
#'  list(quant="fbar", value=0.5, year=1990),
#'  list(quant="catch", value=1, year=1991, relYear=1990),
#'  list(quant="catch", min=10000, year=1993, max=100000))
#' run <- fwd(ple4, sr=predictModel(model=rec~a*ssb*exp(-b*ssb),
#'   params=FLPar(a=9.16, b=3.55e-6)), control=control)
#'
#' # Returns the full comparison table
#' compare(run, control)
#' # Returns a logical vector
#' compare(run, control, simplify=TRUE)

setMethod("compare", signature(result="FLStock", target="fwdControl"),
  function(result, target, simplify=FALSE, tolerance=1e-7) {

    out <- target(target)[, c("year", "season", "unit", "quant")]

    # DROP "season" and/or "unit" if unused
    out <- out[, c(TRUE, unlist(lapply(out[,c("season", "unit")],
      function(x) length(unique(x)))) > 1, TRUE)]

    # EXTRACT quants and years
    quants <- as.character(target(target)[, c("quant")])
    years <- target(target)[, c("year")]
    seasons <- target(target)[, c("season")]
    
    # GET output values
    values <- iters(target)[, "value",]

    # DEAL with unmatched targets (f, ssb_end, ...)
    quants[quants == "f"] <- "fbar"
    quants[quants == "ssb_spawn"] <- "ssb"
    quants[quants == "srp"] <- "ssb"

    # CORRECT values for relyears
    relyears <- target(target)[, c("relYear")]
    
    # IDENTIFY relative targets
    idx <- !is.na(relyears)

    # DEBUG relYear with min/max fails
    if(any(idx)) {
      values[idx] <- mapply(function(x, y)
        do.call(x, list(result))[, ac(y)],
        quants[idx], relyears[idx], SIMPLIFY=FALSE)
    }

    # COMPUTE each distinct quantity once
    uq <- unique(quants)
    full <- lapply(setNames(uq, uq), function(q) do.call(q, list(result)))

    # INDEX by position, bypassing FLQuant `[` dispatch
    res <- Map(function(q, y, s) {
      a <- full[[q]]@.Data
      dn   <- dimnames(a)
      a[, match(ac(y), dn$year), , match(ac(s), dn$season), , , drop=TRUE]
    }, quants, years, seasons)
    
    # COMPUTE results by year
    #res <- Map(function(x, y, z) do.call(x, list(result))[, ac(y), , ac(z)],
    #  quants, years, seasons)
      
    # COMPARE value
    out[, "achieved"] <- mapply(function(x, y)
      isTRUE(all.equal(rep(x, length.out=length(y)), y,
        tolerance=max(tolerance, sqrt(.Machine$double.eps)))),
      x=unname(split(unname(values), row(as.matrix(values)))),
      y=unname(lapply(res, c)))

    # COMPARE limits
    iv <- iters(target)
    nt <- dim(iv)[1]
    vals <- matrix(iv[, "value", , drop=FALSE], nrow=nt)
    mins <- matrix(iv[, "min", , drop=FALSE], nrow=nt)
    maxs <- matrix(iv[, "max", , drop=FALSE], nrow=nt)

    tol <- max(tolerance, sqrt(.Machine$double.eps))

    # LIMIT rows: no value in any iter
    for(i in which(apply(is.na(vals), 1, all))) {
      r <- res[[i]]
      ok <- rep(TRUE, length(r))
      # only the bound(s) present on this row apply
      if(!all(is.na(mins[i,]))) ok <- ok & r >= mins[i,] - tol
      if(!all(is.na(maxs[i,]))) ok <- ok & r <= maxs[i,] + tol
      out$achieved[i] <- isTRUE(all(ok))
    }

    if(simplify)
      return(out$achieved)

    return(out)
  }
)

#' @rdname compare-methods

setMethod("compare", signature(result="fwdControl", target="FLStock"),
  function(result, target, simplify=FALSE, tolerance=1e-7) {
    compare(target, result, simplify=simplify, tolerance=tolerance)
  })

#' @rdname compare-methods
#' @param fishery FLFishery oir FKFisheries object

setMethod("compare", signature(result="FLBiol", target="fwdControl"),
  function(result, target, fishery, simplify=FALSE, tolerance=1e-7) {

    out <- target(target)[, c("year", "season", "unit", "quant", "fishery",
      "catch", "biol")]

    # DROP "season" and/or "unit" if unused
    out <- out[, c(TRUE, unlist(lapply(out[,c("season", "unit")],
      function(x) length(unique(x)))) > 1, rep(TRUE, 4))]

    # IDENTIFY relative targets
    rts <- !is.na(target(target)$relYear)

    # EXTRACT quants and years
    quants <- as.character(target(target)[, c("quant")])
    years <- target(target)[, c("year")]
    
    # GET output values
    values <- iters(target)[, "value",]

    # DEAL with unmatched targets (f, ssb_end, ...)
    quants[quants == "f"] <- "fbar"
    quants[quants == "ssb_spawn"] <- "ssb"
    quants[quants == "srp"] <- "ssb"

    # CORRECT values for relyears
    relyears <- target(target)[, c("relYear")]
    idx <- !is.na(relyears)

    if(any(idx)) {
      values[idx] <- mapply(function(x, y) do.call(x, list(result))[, ac(y)],
        quants[idx], relyears[idx])
    }

    # TODO COMPUTE results by year

    # FOR FLBiol only:
    res <- mapply(function(x, y) do.call(x, list(result))[, ac(y)],
      quants, years, SIMPLIFY=FALSE)
    
    # PER FLFishery

    # COMBINED  

    # COMPARE value
    out[, "achieved"] <- mapply(function(x, y)
      isTRUE(all.equal(rep(x, length.out=length(y)), y, 
        tolerance=max(tolerance, sqrt(.Machine$double.eps)))),
      unname(split(unname(values), row(as.matrix(values)))),
      unname(lapply(res, c)))

    # COMPARE limits
    idx <- is.na(iters(target)[,"value",])
    if(any(idx)) {
      mins <- iters(target)[, "min",]
      maxs <- iters(target)[, "max",]

      # MATCH min/max
      out[idx, "achieved"] <- res[idx] >= mins[idx] && res[idx] <= maxs[idx]
    }

    if(simplify)
      return(out$achieved)

    return(out)
  }
)

# }}}

# partialF {{{

#' @rdname partialF
#' @param biol Position of the biols or biols to do the calculation for.
#' @param fcb FCB matrix of the fishery-catch-biol relationships.

setMethod("partialF", signature(object="FLBiols", fisheries="FLFisheries"),
  function(object, fisheries, biol=seq(length(object)), fcb="missing") {

    # GUESS FCB if missing
    if(missing(fcb))
      fcb <- FCB(object, fisheries)

    # APPLY over object
    res <- lapply(setNames(biol, nm=names(object)[biol]), function(b) {
      # SUBSET fcb for biol
      idx <- fcb[fcb[, "B"] == b,, drop=FALSE]
      # GET FLCatches for biol
      cas <- mapply(function(x, y) x[[y]], x=fisheries[idx[, "F"]], y=idx[,"C"])
      # calc_F
      out <- FLQuants(mapply(calc_F, catch=cas, biol=object[idx[, "B"]],
        effort=lapply(fisheries[idx[, "F"]], effort), SIMPLIFY=FALSE))
      out <- lapply(out, function(x) {
        units(x) <- "f"
        return(x)
        })
      })

    return(res)
  }
)

#' @rdname partialF

setMethod("partialF", signature(object="FLBiol", fisheries="FLFisheries"),
  function(object, fisheries, fcb="missing") {
    partialF(FLBiols(object), fisheries, fcb=fcb)[[1]]
  }
) # }}}

# ssb_flash {{{

#' Spawning stock biomass at the start of the following year
#'
#' Compute spawning stock biomass (SSB) for an
#' \code{\link[FLCore:FLStock-class]{FLStock}}, optionally projecting the
#' stock one year ahead from the survivors of the final data year.
#'
#' \code{ssb_flash} dispatches between the two calculations. If
#' \code{m.spwn} is zero in every cell, it returns \code{ssb_next}; otherwise
#' it returns the plain \code{\link[FLCore]{ssb}} of \code{x}.
#'
#' \code{ssb_next} extends \code{x} by one year with
#' \code{\link[FLCore]{fwdWindow}} (\code{nsq = 1}, so biology and selectivity
#' in the new year are copied from the last data year). Numbers-at-age in the
#' new year are filled with \code{\link[FLCore]{survivors}} of \code{x} for
#' ages above the first, and the first age is set to \code{rec}. SSB is then
#' computed with \code{\link[FLCore]{ssb}}, the first year is dropped, and
#' the year dimnames are shifted back by one. The result has the same year
#' range as \code{x}, but each value is the SSB in the \emph{following} year.
#'
#' @section Warning:
#' The two branches of \code{ssb_flash} return quantities with different
#' timing. \code{ssb_next} gives SSB in year \eqn{t + 1} labelled as year
#' \eqn{t}; \code{ssb} gives SSB in year \eqn{t} labelled as year \eqn{t}.
#'
#' @param x An \code{\link[FLCore:FLStock-class]{FLStock}} with
#'   \code{\link[FLCore]{stock.n}}, \code{\link[FLCore]{stock.wt}},
#'   \code{\link[FLCore]{mat}}, \code{\link[FLCore]{m}},
#'   \code{\link[FLCore]{m.spwn}}, \code{\link[FLCore]{harvest}} and
#'   \code{\link[FLCore]{harvest.spwn}} populated.
#' @param rec Recruitment (age-1 abundance) in the projected year, in the same
#'   units as \code{stock.n(x)}. Defaults to 0, which is only valid when the
#'   first age is immature; if \code{mat(x)} at the first age is above 0 and
#'   \code{rec} is not supplied, \code{ssb_next} stops with an error.
#'
#' @return An \code{\link[FLCore:FLQuant-class]{FLQuant}} of SSB.
#'
#' @seealso \code{\link[FLCore]{ssb}}, \code{\link[FLCore]{survivors}},
#'   \code{\link[FLCore]{fwdWindow}}, \code{\link[FLCore]{dims}},
#'   \code{\link{fwd}}, \code{\link{fwdControl}},
#'   \code{\link[FLCore:FLStock-class]{FLStock}}
#'
#' @rdname ssb_flash
#' @examples
#' data(ple4)
#' # Same values as m.spwn(ple4) is 0
#' ssb_next(ple4)
#' ssb_flash(ple4)
#' # Changing it makes ssb_flash return the current year's SSB
#' m.spwn(ple4) <- 0.5
#' ssb_flash(ple4)
#' ssb_next(ple4)
#' ssb(ple4)

ssb_flash <- function(x, rec = 0) {

  if(all(m.spwn(x) == 0))
     return(ssb_next(x, rec=rec))
  else
    return(ssb(x))
}
# }}}

# ssb_next {{{

#' @rdname ssb_flash
ssb_next <- function(x, rec = 0) {

  # EXTEND by one year
  y <- fwdWindow(x, end=dims(x)$maxyear + 1, nsq=1)

  # ASSIGN survivors
  stock.n(y)[-1, -1] <- survivors(x)[-1, ]

  # WARN if firest age is mature and rec is missing
  if(any(mat(x)[1,] > 0) && missing(rec))
    stop("ssb_next: age-1 abundance in maxyear + 1 is NA; rec must be given") 
  
  # SET rec
  stock.n(y)[1,] <- rec

  # COMPUTE ssb
  res <- ssb(y)[, -1]
  
  # ADJUST dimnames
  dimnames(res)$year <- an(dimnames(res)$year) - 1

  return(res)
}
# }}}

# merge {{{

#' Merge two or more fwdControl objects
#'
#' Combines several `fwdControl` objects into one by stacking their `target`
#' tables and joining their `iters` arrays along the first (row) dimension.
#'
#' Despite its name, this is a row-wise concatenation (like `rbind`), not a
#' key-based join. Rows are kept in the order the objects are supplied.
#'
#' If the objects differ in number of iterations, they must be compatible:
#' every object must have either 1 or N iterations, with a single N. Objects
#' with 1 iteration are propagated to N.
#'
#' @param x A [fwdControl-class] object.
#' @param y A [fwdControl-class] object.
#' @param ... Further [fwdControl-class] objects to merge.
#'
#' @return A [fwdControl-class] object whose `target` has `sum(nrow(target))`
#'   rows and whose `iters` is an array of dimensions
#'   `[total rows, 3 (min, value, max), max iters]`.
#'
#' @details Row order in the output follows the order of the arguments.
#'
#' @name merge
#' @rdname merge-fwdControl
#' @aliases merge,fwdControl,fwdControl-method
#'
#' @seealso [fwdControl()], [propagate()]
#'
#' @examples
#' ctl1 <- fwdControl(year=2010:2015, quant="f", value=seq(1, 1.3, length=6))
#' ctl2 <- fwdControl(year=2010:2015, quant="catch", max=10000)
#' merge(ctl1, ctl2)

setMethod("merge", signature(x="fwdControl", y="fwdControl"),
  function(x, y, ...) {

  # PARSE args
  args <- c(list(x, y), list(...))

  # RBIND @target
  target <- do.call(rbind, lapply(args, slot, "target"))

  # MERGE @iters
  its <- lapply(args, slot, "iters")

  # rows per ctrl
  ros <- unlist(lapply(its, nrow))
  pos <- c(1, ros[-length(ros)] + 1)
  nros <- sum(ros)
  
  # DEAL with different iters
  nits <- unique(unlist(lapply(its, function(x) dim(x)[3])))

  # IF 1 Vs N, propagate
  if(length(nits) == 2 & min(nits) == 1) {
    args <- lapply(args, propagate, max(nits))
  } else if(length(unique(nits)) > 2 & min(nits) != 1) {
    stop("fwdControl objects must have compatible (1 &| N) iters, ", nits[nits>1], " found.")
  }

  iters <- array(dim=c(nros, 3, max(nits)), dimnames=list(row=seq(nros),
      val=c("min", "value", "max"), iter=seq(max(nits))))
 
  for(i in seq(its))
    iters[seq(pos[i], length=ros[i]), ,]  <- c(its[[i]])

  return(fwdControl(target=target, iters=iters))
})

# }}}

# iter(fwdControl) {{{
setMethod('iter', signature(obj="fwdControl"),
  function(obj, iter) {

    if(dim(obj@iters)[3] > 1) {
      iters(obj) <- iters(obj)[,, iter]
    }

    return(obj)
  }
) # }}}
