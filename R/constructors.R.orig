# constructors.R - Constructor methods for fwdControl
# FLasher/R/constructors.R

# Copyright European Union, 2016
# Author: Iago Mosqueira (EC JRC) <iago.mosqueira@ec.europa.eu>
#
# Distributed under the terms of the European Union Public Licence (EUPL) V.1.1.

# .mergeDuplicatedTargets {{{

# MERGE targets that are identical in all 'target' columns (e.g. a 'value' target
# and a 'min' target for the same year and quant) into a single row, cell by cell
# over 'min', 'value' and 'max'. NA cells are filled from the other rows of the
# same group; a cell set in more than one row must agree, or an error is raised.
# The first row of each group is kept, so row order is preserved.
.mergeDuplicatedTargets <- function(trg, ite) {

  dup <- duplicated(trg)

  if(!any(dup))
    return(list(trg=trg, ite=ite))

  # ROW key, as list columns (e.g. biol) have to be collapsed to compare
  key <- do.call(paste, c(lapply(trg, function(x)
    vapply(x, function(y) paste(as.character(y), collapse=","), character(1))),
    sep="\r"))

  for(k in unique(key[dup])) {

    rows <- which(key == k)
    merged <- ite[rows[1], , , drop=FALSE]

    for(r in rows[-1]) {
      nxt <- ite[r, , , drop=FALSE]

      if(any(!is.na(merged) & !is.na(nxt) & merged != nxt))
        stop("Duplicated targets in rows ", paste(rows, collapse=", "),
          " have conflicting values for the same 'min', 'value' or 'max'")

      take <- is.na(merged)
      merged[take] <- nxt[take]
    }
    ite[rows[1], , ] <- merged
  }

  return(list(trg=trg[!dup, , drop=FALSE], ite=ite[!dup, , , drop=FALSE]))
}
# }}}

# fwdControl(target='data.frame', iters='array') {{{

#' fwdControl constructor for data.frame and array
#' @rdname fwdControl
setMethod('fwdControl', signature(target='data.frame', iters='array'),
  function(target, iters, ...) {
    
    # dimensions
    dtg <- dim(target)
    dit <- dim(iters)
    dni <- dimnames(iters)
    
    # COMPLETE df
    trg <- new('fwdControl')@target[rep(1, nrow(target)),]
    
    # HACK: drop rownames
    rownames(trg) <- NULL
    
    # CONVERT year to integer
    if('year' %in% names(target))
      target$year <- as.integer(target$year)
    # ASSIGN to trg, DROP 'min', 'value', 'max'
    trg[, names(target)[names(target) %in% names(trg)]] <- target

    # HACK: reassign quant to keep factors
    trg[,'quant']  <- factor(target$quant, levels=.qlevels)

    # MASTER iters
    ite <- array(NA, dim=c(dtg[1], 3, dit[length(dit)]),
      dimnames=list(row=seq(dtg[1]), val=c('min', 'value', 'max'),
      iter=seq(dit[length(dit)])))

    # MATCH arrays
    if(identical(dim(iters), dim(ite))) {
       ite[,,] <- iters
    # DIMNAMES in array?
    } else if(!is.null(dni)) {
      ite[, dni[['val']], ] <- iters
    # or NOT
    } else {
      # 2D or dim[2] == 1, assign to 'value'
      if(length(dit) == 2 | dit[2] == 1) {
        ite[,'value',] <- iters
      # 3D
      } else {
        ite[,,] <- iters
      }
    }

    # TODO CHECK quant ~ dims

    # TODO Default fcb

    # REORDER by year, season, value/min-max
    idx <- targetOrder(trg, ite)
    trg <- trg[idx,]
    row.names(trg) <- seq(len=nrow(trg))

    ite <- ite[idx,,,drop=FALSE]
    rownames(ite) <- seq(len=nrow(trg))
    
    # FIND duplicates (e.g. a 'value' and a 'min' target for the same year and
    # quant) and MERGE them into one row, cell by cell over min, value and max
    if(anyDuplicated(trg)) {
      mrg <- .mergeDuplicatedTargets(trg, ite)
      trg <- mrg$trg
      ite <- mrg$ite

      # RE-SET rownames
      row.names(trg) <- seq(len=nrow(trg))
      rownames(ite) <- seq(len=nrow(trg))
    }

    # CHECK no duplicates
    if(any(duplicated(trg)))
      stop("target contains duplicated rows, cannot solve")

    return(new('fwdControl', target=trg, iters=ite, ...))
  }
) 
# }}}

# fwdControl(target='data.frame', iters='numeric') {{{

#' @rdname fwdControl

setMethod('fwdControl', signature(target='data.frame', iters='numeric'),
  function(target, iters, ...) {

  if(length(iters) > 1)
    stop("'iters' must be of length 1 or of class 'array'")

  # CREATE w/ empty iters
  res <- fwdControl(target=target, ...)
  # then EXTEND
  resits <- res@iters[,,rep(1, iters), drop=FALSE]
  # HACK: fix iters dimnames$iter
  dimnames(resits)$iter <- seq(1, iters)
  res@iters <- resits

  return(res)

  }
) # }}}

# fwdControl(target='data.frame', iters='missing') {{{

#' @rdname fwdControl
#' @examples
#' # Vector of values by year
#' fwdControl(data.frame(year=2010:2015, quant="f", value=seq(1, 1.3, length=6)))
#' # Two targets, with ranges for one
#' fwdControl(data.frame(year=rep(2010:2015, each=2),
#'   quant=c("f", "catch"),
#'   min=c(rbind(NA, 20000)), max=c(rbind(NA, 30000)),
#'   value=c(rbind(seq(1, 1.3, length=6), NA))))

setMethod('fwdControl', signature(target='data.frame', iters='missing'),
  function(target, ...) {
    
    # CREATE iters
    dti <- dim(target)

    ite <- array(NA, dim=c(dti[1], 3, 1), dimnames=list(row=1:dti[1], 
      val=c('min', 'value', 'max'), iter=1))

    # FIND val names in target
    vns <- c('min', 'value', 'max')
    nms <- vns %in% colnames(target)
    ite[, vns[nms], 1] <- unlist(c(target[,vns[nms]]))

    # DROP value, min, max
    target <- target[!colnames(target) %in% vns[nms]]
    
    return(fwdControl(target=target, iters=ite, ...))
  }
)
# }}}

# fwdControl(target='list', iters='missing') {{{

#' fwdControl constructor for list and missing
#' @rdname fwdControl
#' @examples
#' # Single target value
#' fwdControl(list(year=2010:2014, quant='catch', value=2900))  
#' # One value per target (year)
#' fwdControl(list(year=2010:2014, quant='catch', value=seq(2900, 3500, length=5)))  
#' # With 40 values (iters) in each target
#' fwdControl(list(year=2010:2014, quant='catch',
#'   value=rnorm(200, seq(2900, 3500, length=5))))
#' # lapply can be used to constructs a list
#' fwdControl(lapply(2005:2020, function(x) list(quant="catch",
#'   value=runif(1, 1e5, 1e6), year=x)))
#' fwdControl(lapply(2005, function(x) list(quant="catch",
#'   value=runif(1, 1e5, 1e6), year=x)))

setMethod('fwdControl', signature(target='list', iters='missing'),
  function(target, ...) {
 
    # target is LIST of LISTS
    if(is(target[[1]], 'list')) {

      inp <- lapply(target, function(x) do.call('parsefwdList', x))

      # target LIST of length 1
      if(length(inp) == 1) {
        return(do.call('fwdControl', c(inp[[1]], list(...))))
      }

      # target
      trg <- do.call('rbind', c(lapply(inp, '[[', 'target'),
        stringsAsFactors=FALSE))

      # iters
      ites <- lapply(inp, '[[', 'iters')
      
      # dims as 'row', 'val', 'iters'
      dms <- Reduce('rbind', lapply(ites, dim))

      # CHECK iters match (1/N)
      its <- max(dms[,3])
      if(any(dms[,3][dms[,3] > 1] != its))
        stop(paste("Number of iterations in 'iters' must be 1 or", its))

      # EXPAND to max iters
      ites[dms[,3] != its]  <- lapply(ites[dms[,3] != its],
        function(x) array(x, dim=c(dim(x)[-3], its)))

      # FINAL array
      # dim, sum over rows
      dms <- c(3, its, sum(dms[,1]))
      ite <- array(NA, dim=dms, dimnames=list(val=c('min', 'value', 'max'),
        iters=seq(its), row=seq(dms[3])))

      ite[] <- Reduce(c, lapply(ites, function(x) c(aperm(x, c(2,3,1)))))

      # APERM to 'row', 'val', 'iter'
      ite <- aperm(ite, c(3, 1, 2))

      return(fwdControl(target=trg, iters=ite, ...))
    }

    inp <- do.call('parsefwdList', target)
 
    return(do.call('fwdControl', c(inp, list(...))))
    
  }
) # }}}

# fwdControl(target='list', iters='list') {{{

#' fwdControl constructor for a series of lists
#' @rdname fwdControl
setMethod('fwdControl', signature(target='list', iters='list'),
  function(target, iters, ...) {
    
    args <- list(...)

    # EXTRACT FCB from args
    if(any(names(args) == 'FCB')) {
      nfcb <- match("FCB", names(args))
      FCB <- args[nfcb]
      args <- args[-nfcb]
    } else {
      FCB=NULL
    }

    # MERGE all but FCB
    target <- c(list(target, iters), args)
    
    return(do.call('fwdControl',
      c(list(target=target), FCB)))
  }
) # }}}

# fwdControl(target='missing', iters='missing') {{{

#' @rdname fwdControl

setMethod('fwdControl', signature(target='missing', iters='missing'),
  function(...) {

    args <- list(...)

    # EMPTY
    if(length(args) == 0)
      return(new("fwdControl"))

    return(fwdControl(target=args))
  }
)

# }}}

# fwdControl(target='FLQuant', iters='missing') {{{

#' @rdname fwdControl
#' @param quant name of target to assign 'FLQuant' to, 'character'
#' @examples
#' # FLQuant, needs 'quant' name
#' fwdControl(FLQuant(0.2, dimnames=list(year=2000)), quant="fbar")

setMethod('fwdControl', signature(target='FLQuant', iters='missing'),
  function(target, quant, ...) {

    # COERCE to named FLQuants
    target <- list(target)
    names(target) <- quant
    target <- as(FLQuants(target), "fwdControl")
    
    # PARSE extra arguments
    args <- list(...)
    target(target)[, names(args)] <- args

    return(target)
  }
)
# }}}
