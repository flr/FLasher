# Maintainer: Finlay Scott, JRC
# Distributed under the terms of the European Union Public Licence (EUPL) V.1.1.

test_that("list constructor - single iter",{
    nyears <- round(runif(1,min=5,max=15))
    inityear <- round(runif(1,min=1990,max=2000)) 
    years <- inityear:(inityear+nyears-1)
    relinityear <- round(runif(1,min=1990,max=2000)) 
    relyears <- relinityear:(relinityear+nyears-1)
    value <- rnorm(nyears)
    min_value <- rnorm(nyears)
    max_value <- rnorm(nyears)
    quant <- sample(FLasher:::.qlevels,1)
    biol <- as.character(signif(rnorm(1)*1000,3))
    # Single value, single iter
    test <- fwdControl(list(year=years, quant=quant, value=value[1], biol=biol))
    expect_equal(nrow(test@target),nyears)
    expect_equal(test@target$year,years)
    expect_equal(as.character(test@target$quant),rep(quant,nyears))
    expect_equal(unname(test@iters[,"value",]),rep(value[1],nyears))
    expect_equal(as.character(test@target$biol),rep(biol,nyears))
    # Target vector, single iter
    test <- fwdControl(list(year=years, quant=quant, value=value, biol=biol))
    expect_equal(nrow(test@target),nyears)
    expect_equal(test@target$year,years)
    expect_equal(as.character(test@target$quant),rep(quant,nyears))
    expect_equal(unname(test@iters[,"value",]),value)
    expect_equal(as.character(test@target$biol),rep(biol,nyears))
    # Relative target
    test <- fwdControl(list(year=years, relYear=relyears, biol=biol, quant=quant, value=value))
    expect_equal(nrow(test@target),nyears)
    expect_equal(test@target$year,years)
    expect_equal(test@target$relYear,relyears)
    expect_equal(as.character(test@target$biol),rep(biol,nyears))
    expect_equal(as.character(test@target$quant),rep(quant,nyears))
    expect_equal(unname(test@iters[,"value",]),value)
    # Bounds min
    test <- fwdControl(list(year=years, quant=quant, biol=biol, min=min_value[1]))
    expect_equal(unname(test@iters[,"min",]), rep(min_value[1], nyears))
    expect_true(all(is.na(test@iters[,"value",])))
    expect_true(all(is.na(test@iters[,"max",])))
    test <- fwdControl(list(year=years, quant=quant, biol=biol, min=min_value))
    expect_equal(unname(test@iters[,"min",]), min_value)
    expect_true(all(is.na(test@iters[,"value",])))
    expect_true(all(is.na(test@iters[,"max",])))
    # Bounds max
    test <- fwdControl(list(year=years, quant=quant, biol=biol, max=max_value[1]))
    expect_equal(unname(test@iters[,"max",]), rep(max_value[1], nyears))
    expect_true(all(is.na(test@iters[,"value",])))
    expect_true(all(is.na(test@iters[,"min",])))
    test <- fwdControl(list(year=years, quant=quant, biol=biol, max=max_value))
    expect_equal(unname(test@iters[,"max",]), max_value)
    expect_true(all(is.na(test@iters[,"value",])))
    expect_true(all(is.na(test@iters[,"min",])))
    # Bounds min & max
    test <- fwdControl(list(year=years, quant=quant, biol=biol, max=max_value[1], min=min_value[1]))
    expect_equal(unname(test@iters[,"max",]), rep(max_value[1], nyears))
    expect_equal(unname(test@iters[,"min",]), rep(min_value[1], nyears))
    expect_true(all(is.na(test@iters[,"value",])))
    test <- fwdControl(list(year=years, quant=quant, biol=biol, max=max_value, min=min_value))
    expect_equal(unname(test@iters[,"max",]), max_value)
    expect_equal(unname(test@iters[,"min",]), min_value)
    expect_true(all(is.na(test@iters[,"value",])))
})

test_that("list constructor multiple lists",{
    nyears <- round(runif(1,min=5,max=15))
    inityear <- round(runif(1,min=1990,max=2000)) 
    years <- inityear:(inityear+nyears-1)
    relinityear <- round(runif(1,min=1990,max=2000)) 
    relyears <- relinityear:(relinityear+nyears-1)
    value1 <- rnorm(nyears)
    value2 <- rnorm(nyears)
    value3 <- rnorm(nyears)
    min_value1 <- rnorm(nyears)
    max_value1 <- rnorm(nyears)
    min_value2 <- rnorm(nyears)
    max_value2 <- rnorm(nyears)
    min_value3 <- rnorm(nyears)
    max_value3 <- rnorm(nyears)
    # Draw all quants at once, without replacement, so that no two targets share a quant
    quants <- sample(FLasher:::.qlevels, 3)
    quant1 <- quants[1]; quant2 <- quants[2]; quant3 <- quants[3]
    biol <- as.character(signif(rnorm(1)*1000,3))
    fishery <- as.character(signif(rnorm(1)*1000,3))
    catch <- as.character(signif(rnorm(1)*1000,3))

    # Two lists
    test <- fwdControl(
        list(year=years, quant=quant1, value=value1, biol=biol),
        list(year=years, quant=quant2, value=value2, fishery=fishery, catch=catch))
    expect_equal(nrow(test@target), 2*nyears)
    expect_equal(test@target$year, rep(years, each=2))
    # Cannot guarantee order within years
    # Check that F, C and B have been set correctly
    # Test value - each 'year' should have the two values in the iter array
    for (yr in years){
        trgt <- subset(test@target,year==yr)
        expect_equal(nrow(trgt),2)
        # one row has F and C, the other B
        for (i in 1:nrow(trgt)){
            expect_true((all(is.na(trgt[i,c("fishery","catch")])) & (trgt[i,"biol"] == biol)) | ((trgt[i,"fishery"] == fishery) & (trgt[i,"catch"] == catch) & is.na(trgt[i,"biol"])))
        }
    }
    for (i in 1:nyears){
        expect_true(all(test@iters[((i-1)*2+1):((i-1)*2+2),"value",] %in% c(value1[i], value2[i])))
    }
    expect_true(all(is.na(test@iters[,"min",])))
    expect_true(all(is.na(test@iters[,"max",])))

    # Two lists with relYear
    test <- fwdControl(
        list(year=years, quant=quant1, value=value1, biol=biol),
        list(year=years, relYear=relyears, quant=quant2, value=value2, fishery=fishery, catch=catch))
    expect_equal(nrow(test@target), 2*nyears)
    expect_equal(test@target$year, rep(years, each=2))
    # Rel year and F, C, B
    for (yr in years){
        trgt <- subset(test@target,year==yr)
        expect_equal(nrow(trgt),2)
        # one row has relyear, F and C, the other B
        for (i in 1:nrow(trgt)){
            expect_true((all(is.na(trgt[i,c("fishery","catch", "relYear")])) & (trgt[i,"biol"] == biol)) | ((trgt[i,"relYear"] == relyears[which(years == yr)]) & (trgt[i,"fishery"] == fishery) & (trgt[i,"catch"] == catch) & is.na(trgt[i,"biol"])))
        }
    }
    # Test value
    for (i in 1:nyears){
        expect_true(all(test@iters[((i-1)*2+1):((i-1)*2+2),"value",] %in% c(value1[i], value2[i])))
    }
    expect_true(all(is.na(test@iters[,"min",])))
    expect_true(all(is.na(test@iters[,"max",])))

    # Two lists with relYear and min bounds
    test <- fwdControl(
        list(year=years, quant=quant1, value=value1, biol=biol),
        list(year=years, relYear=relyears, quant=quant2, min=min_value2, fishery=fishery, catch=catch))
    expect_equal(nrow(test@target), 2*nyears)
    expect_equal(test@target$year, rep(years, each=2))
    # Rel year and F, C, B
    for (yr in years){
        trgt <- subset(test@target,year==yr)
        expect_equal(nrow(trgt),2)
        # one row has relyear, F and C, the other B
        for (i in 1:nrow(trgt)){
            expect_true((all(is.na(trgt[i,c("fishery","catch", "relYear")])) & (trgt[i,"biol"] == biol)) | ((trgt[i,"relYear"] == relyears[which(years == yr)]) & (trgt[i,"fishery"] == fishery) & (trgt[i,"catch"] == catch) & is.na(trgt[i,"biol"])))
        }
    }
    expect_equal(nrow(test@iters),nyears*2)
    # Test value - we cannot guarantee that min / max always come last in order
    for (i in nrow(test@iters)){
        (is.na(test@iters[i,"min",]) & test@iters[i,"value",] %in% value1[ceiling(i/2)]) | (test@iters[i,"min",] %in% min_value2[ceiling(i/2)] & is.na(test@iters[i,"value",]))
    }
    expect_true(all(is.na(test@iters[,"max",])))

    # Two lists with relYear and max bounds
    test <- fwdControl(
        list(year=years, quant=quant1, value=value1, biol=biol),
        list(year=years, relYear=relyears, quant=quant2, max=max_value2, fishery=fishery, catch=catch))
    expect_equal(nrow(test@target), 2*nyears)
    expect_equal(test@target$year, rep(years, each=2))
    # Rel year and F, C, B
    for (yr in years){
        trgt <- subset(test@target,year==yr)
        expect_equal(nrow(trgt),2)
        # one row has relyear, F and C, the other B
        for (i in 1:nrow(trgt)){
            expect_true((all(is.na(trgt[i,c("fishery","catch", "relYear")])) & (trgt[i,"biol"] == biol)) | ((trgt[i,"relYear"] == relyears[which(years == yr)]) & (trgt[i,"fishery"] == fishery) & (trgt[i,"catch"] == catch) & is.na(trgt[i,"biol"])))
        }
    }
    expect_equal(nrow(test@iters),nyears*2)
    # Test value - we cannot guarantee that max / max always come last in order
    for (i in nrow(test@iters)){
        (is.na(test@iters[i,"max",]) & test@iters[i,"value",] %in% value1[ceiling(i/2)]) | (test@iters[i,"max",] %in% max_value2[ceiling(i/2)] & is.na(test@iters[i,"value",]))
    }
    expect_true(all(is.na(test@iters[,"min",])))

    # Two lists with relYear and min and max bounds - fails as above
    test <- fwdControl(
        list(year=years, quant=quant1, value=value1, biol=biol),
        list(year=years, relYear=relyears, quant=quant2, min=min_value2, max=max_value2, fishery=fishery, catch=catch))
    expect_equal(nrow(test@target), 2*nyears)
    expect_equal(test@target$year, rep(years, each=2))
    # Rel year and F, C, B
    for (yr in years){
        trgt <- subset(test@target,year==yr)
        expect_equal(nrow(trgt),2)
        # one row has relyear, F and C, the other B
        for (i in 1:nrow(trgt)){
            expect_true((all(is.na(trgt[i,c("fishery","catch", "relYear")])) & (trgt[i,"biol"] == biol)) | ((trgt[i,"relYear"] == relyears[which(years == yr)]) & (trgt[i,"fishery"] == fishery) & (trgt[i,"catch"] == catch) & is.na(trgt[i,"biol"])))
        }
    }
    # Test value - we cannot guarantee that max / max always come last in order
    for (i in nrow(test@iters)){
        (is.na(test@iters[i,"max",]) & is.na(test@iters[i,"min",]) & test@iters[i,"value",] %in% value1[ceiling(i/2)]) | (test@iters[i,"min",] %in% min_value2[ceiling(i/2)] & test@iters[i,"max",] %in% max_value2[ceiling(i/2)] & is.na(test@iters[i,"value",]))
    }

    # Multiple lists
    # Assume that order is order of the lists, then ordered by year
    # Else very complicated
    test <- fwdControl(
        list(year=years, quant=quant1, value=value1, biol=biol),
        list(year=years, relYear = relyears, quant=quant2, max=max_value2, biol=biol),
        list(year=years, quant=quant3, min=min_value3, fishery=fishery, catch=catch))
    # Check year
    expect_equal(nrow(test@target), 3*nyears)
    expect_equal(test@target$year, rep(years, each=3))
    # Check relYear - second list
    list1indices <- (1:(3*nyears)) %in% seq(1, 3*nyears-2, by=3)
    list2indices <- (1:(3*nyears)) %in% seq(2, 3*nyears-1, by=3)
    list3indices <- (1:(3*nyears)) %in% seq(3, 3*nyears, by=3)
    expect_equal(test@target$relYear[list2indices], relyears)
    expect_true(all(is.na(test@target$relYear[!list2indices])))
    # F,C and B
    expect_equal(test$biol[list1indices], rep(biol, nyears))
    expect_true(all(is.na(test@target[list1indices, c("fishery","catch")])))
    expect_equal(test$biol[list2indices], rep(biol, nyears))
    expect_true(all(is.na(test@target[list2indices, c("fishery","catch")])))
    expect_equal(test$catch[list3indices], rep(catch, nyears))
    expect_equal(test$fishery[list3indices], rep(fishery, nyears))
    expect_true(all(is.na(test@target[list3indices, "biol"])))
    # Values - expect order to be determined by order of lists
    expect_equal(unname(test@iters[list1indices,"value",]), value1)
    expect_true(all(is.na(test@iters[!list1indices,"value",])))
    expect_equal(unname(test@iters[list2indices,"max",]), max_value2)
    expect_true(all(is.na(test@iters[!list2indices,"max",])))
    expect_equal(unname(test@iters[list3indices,"min",]), min_value3)
    expect_true(all(is.na(test@iters[!list3indices,"min",])))
})


test_that("list constructor - iters",{
set.seed(42)
    nyears <- round(runif(1,min=5,max=15))
    value <- rnorm(nyears)
    inityear <- round(runif(1,min=1990,max=2000)) 
    years <- inityear:(inityear+nyears-1)
    relinityear <- round(runif(1,min=1990,max=2000)) 
    relyears <- relinityear:(relinityear+nyears-1)
    quants <- sample(FLasher:::.qlevels, 2)
    quant1 <- quants[1]; quant2 <- quants[2]
    biol <- as.character(signif(rnorm(1)*1000,3))
    fishery <- as.character(signif(rnorm(1)*1000,3))
    catch <- as.character(signif(rnorm(1)*1000,3))
    # Assume FCB columns and relyear and all that are OK - just check values

    # Multiple values over years and different over multiple iterations 
    # How are values recycled? by year or by iter?
    niters <- round(runif(1,min=5,max=15))
    nvalue <- rnorm(nyears * niters)
    test <- fwdControl(list(year=years, quant=quant1, value=nvalue))
    expect_equal(nrow(test@target), nyears)
    expect_equal(dim(test@iters)[1], nyears)
    expect_equal(dim(test@iters)[3], niters)
    # Check recycling - years before iters
    expect_equal(nvalue, c(test@iters[,"value",]))

    # Two lists, one with iterations and years in the value, one with a single value for all years and iters
    niters <- round(runif(1,min=5,max=15))
    nvalue <- rnorm(nyears * niters)
    test <- fwdControl(list(year=years, quant=quant1, value=nvalue), # iters
      list(year=years, quant=quant2, min=value[1])) # no iters
    expect_equal(nrow(test@target), 2*nyears)
    expect_equal(dim(test@iters)[1], 2*nyears)
    expect_equal(dim(test@iters)[3], niters)
    # Values
    expect_equal(nvalue, c(test@iters[seq(1,(nyears*2)-1,2),"value",]))
    expect_equal(rep(value[1],nyears*niters), c(test@iters[seq(2,nyears*2,2),"min",]))

    # Two lists, one with iterations and years in the value, one with a single value for all years and iters
    niters <- round(runif(1,min=5,max=15))
    nvalue <- rnorm(nyears * niters)
    test <- fwdControl(list(year=years, quant=quant1, value=nvalue), # iters
                       list(year=years, quant=quant2, min=value)) # no iters
    expect_equal(nrow(test@target), 2*nyears)
    expect_equal(dim(test@iters)[1], 2*nyears)
    expect_equal(dim(test@iters)[3], niters)
    # Values - all iters of min are the same
    expect_equal(nvalue, c(test@iters[seq(1,(nyears*2)-1,2),"value",]))
    expect_equal(rep(value,niters), c(test@iters[seq(2,nyears*2,2),"min",]))

    # Same single value over years but different over multiple iterations 
    niters <- nyears+1
    nvalue <- rnorm(niters)
    test <- fwdControl(list(year=years, quant=quant1, value=rep(nvalue, each=nyears)))
    expect_equal(dim(test@iters), c(nyears,3,niters))
    expect_equal(c(test@iters[,"value",]), rep(nvalue, each=nyears))

#    # Without a list? What is this?
#    # this is dangerous - not allow this
#    test <- fwdControl(year=years, quant=quant1, value=nvalue)
})

test_that(".mergeDuplicatedTargets merges cell by cell", {
  # n rows, 3 values (min, value, max), 2 iters; 'cells' fills one val of one row
  mk_ite <- function(n, cells) {
    ite <- array(NA_real_, dim=c(n, 3, 2),
      dimnames=list(row=seq(n), val=c("min", "value", "max"), iter=1:2))
    for(cl in cells) ite[cl$row, cl$val, ] <- cl$x
    ite
  }
  mk_trg <- function(quants) {
    trg <- data.frame(year=2000L, quant=factor(quants, levels=FLasher:::.qlevels),
      stringsAsFactors=FALSE)
    trg$biol <- as.list(rep(NA_integer_, nrow(trg)))
    trg
  }
  full <- c(min=0.1, value=1.5, max=9.9)

  # min, value and max in three rows: every order gives the same merged row
  perms <- list(c(1,2,3), c(1,3,2), c(2,1,3), c(2,3,1), c(3,1,2), c(3,2,1))
  vals <- c("min", "value", "max")
  for(p in perms) {
    ite <- mk_ite(3, lapply(1:3, function(i)
      list(row=i, val=vals[p[i]], x=full[[vals[p[i]]]] + c(0, 0.01))))
    res <- FLasher:::.mergeDuplicatedTargets(mk_trg(rep("f", 3)), ite)
    expect_equal(nrow(res$trg), 1)
    expect_equal(dim(res$ite), c(1, 3, 2))
    expect_equal(unname(res$ite[1, "min", ]), full[["min"]] + c(0, 0.01))
    expect_equal(unname(res$ite[1, "value", ]), full[["value"]] + c(0, 0.01))
    expect_equal(unname(res$ite[1, "max", ]), full[["max"]] + c(0, 0.01))
  }

  # pairs, in both orders: no cell is lost
  for(pr in list(c("value", "min"), c("value", "max"), c("min", "max")))
    for(v in list(pr, rev(pr))) {
      ite <- mk_ite(2, list(list(row=1, val=v[1], x=c(1, 2)), list(row=2, val=v[2], x=c(3, 4))))
      res <- FLasher:::.mergeDuplicatedTargets(mk_trg(c("f", "f")), ite)
      expect_equal(nrow(res$trg), 1)
      expect_equal(unname(res$ite[1, v[1], ]), c(1, 2))
      expect_equal(unname(res$ite[1, v[2], ]), c(3, 4))
    }

  # only duplicates are merged, and the order of the remaining rows is kept
  ite <- mk_ite(5, list(list(row=1, val="value", x=c(1, 1)), list(row=3, val="min", x=c(2, 2)),
    list(row=2, val="value", x=c(3, 3)), list(row=4, val="max", x=c(4, 4)),
    list(row=5, val="value", x=c(5, 5))))
  res <- FLasher:::.mergeDuplicatedTargets(mk_trg(c("f", "catch", "f", "catch", "effort")), ite)
  expect_equal(as.character(res$trg$quant), c("f", "catch", "effort"))
  expect_equal(unname(res$ite[, "min", 1]), c(2, NA, NA))
  expect_equal(unname(res$ite[, "value", 1]), c(1, 3, 5))
  expect_equal(unname(res$ite[, "max", 1]), c(NA, 4, NA))

  # no duplicates: returned untouched
  ite <- mk_ite(2, list(list(row=1, val="value", x=c(1, 1))))
  res <- FLasher:::.mergeDuplicatedTargets(mk_trg(c("f", "catch")), ite)
  expect_identical(res$ite, ite)

  # a cell set to different values in two rows is an error, with a clear message
  ite <- mk_ite(2, list(list(row=1, val="value", x=c(1, 1)), list(row=2, val="value", x=c(2, 2))))
  expect_error(FLasher:::.mergeDuplicatedTargets(mk_trg(c("f", "f")), ite), "conflicting")
})

test_that("list constructor - duplicated targets are merged", {
  years <- 2000:2002
  value <- c(0.1, 0.2, 0.3)
  # check one merged target, whatever the order of the rows
  check <- function(test, min=NA_real_, max=NA_real_) {
    expect_equal(nrow(test@target), length(years))
    ord <- order(test@target$year)
    expect_equal(test@target$year[ord], years)
    expect_equal(unname(test@iters[ord, "value", 1]), value)
    expect_equal(unname(test@iters[ord, "min", 1]), rep(min, 3))
    expect_equal(unname(test@iters[ord, "max", 1]), rep(max, 3))
  }
  # 'value' and 'min' for the same year and quant end up in one row
  check(fwdControl(list(year=years, quant="f", value=value),
    list(year=years, quant="f", min=0.05)), min=0.05)
  check(fwdControl(list(year=years, quant="f", min=0.05),
    list(year=years, quant="f", value=value)), min=0.05)
  # 'min', 'max' and 'value' in three lists
  check(fwdControl(list(year=years, quant="f", max=0.9),
    list(year=years, quant="f", value=value),
    list(year=years, quant="f", min=0.05)), min=0.05, max=0.9)
  # the same cell set twice to different values is an error
  expect_error(fwdControl(list(year=2000, quant="f", value=0.1),
    list(year=2000, quant="f", value=0.2)), "conflicting")
})

test_that("Biol based targets with list of Biols",{
    nyears <- round(runif(1,min=5,max=15))
    value <- rnorm(nyears)
    inityear <- round(runif(1,min=1990,max=2000)) 
    years <- inityear:(inityear+nyears-1)
    fcb <- matrix(c(1,1,1,2,1,2), nrow=2, ncol=3, dimnames=list(1:2,c("F","C","B")))
    # biol by number
    ctrl <- fwdControl(list(year=years, quant="catch", value=value, biol=G(1,2)), FCB=fcb)
    expect_equal(unname(ctrl@iters[,"value",]), value)
    expect_is(ctrl$biol, "list")
    dump <- lapply(ctrl$biol, function(x){expect_equal(x, c(1,2))})
    # biol by name
    ctrl <- fwdControl(list(year=years, quant="catch", value=value, biol=G("ple","sol")), FCB=fcb)
    expect_equal(unname(ctrl@iters[,"value",]), value)
    expect_is(ctrl$biol, "list")
    dump <- lapply(ctrl$biol, function(x){expect_equal(x, c("ple","sol"))})
    # iterations in the target
    niters <- round(runif(1,min=10,max=20))
    nvalue <- rnorm(niters*nyears)
    ctrl <- fwdControl(list(year=years, quant="catch", value=nvalue, biol=G("ple","sol")), FCB=fcb)
    expect_equal(unname(c(ctrl@iters[,"value",])), nvalue)
    # relative target
    ctrl <- fwdControl(list(year=years, quant="catch", value=value, biol=G("ple","sol"), relYear=years-1, relBiol=G("ple","sol")), FCB=fcb)
    expect_equal(unname(ctrl@iters[,"value",]), value)
    expect_is(ctrl$biol, "list")
    dump <- lapply(ctrl$biol, function(x){expect_equal(x, c("ple","sol"))})
    expect_is(ctrl$relBiol, "list")
    dump <- lapply(ctrl$relBiol, function(x){expect_equal(x, c("ple","sol"))})
})


test_that("Combined fishery / catch lists",{
    nyears <- round(runif(1,min=5,max=15))
    value <- rnorm(nyears)
    inityear <- round(runif(1,min=1990,max=2000)) 
    years <- inityear:(inityear+nyears-1)
    # Two fisheries, one catch each, fishing on same single biol
    fcb <- matrix(c(1,2,1,1,1,1), nrow=2, ncol=3, dimnames=list(1:2,c("F","C","B")))
    ctrl <- fwdControl(list(year=years, quant="catch", value=value, fishery=G("bt", "gn"), catch=G("btc", "gnc")))
    expect_equal(unname(ctrl@iters[,"value",]), value)
    expect_is(ctrl$fishery, "list")
    expect_is(ctrl$catch, "list")
    dump <- lapply(ctrl$fishery, function(x){expect_equal(x, c("bt","gn"))})
    dump <- lapply(ctrl$catch, function(x){expect_equal(x, c("btc","gnc"))})
})

test_that("FLPar is handled specially",{

  value <- FLPar(FMSY=rnorm(50, 0.5, 3))
  ctrl <- fwdControl(year=1980:2000, quant="f", value=value)
  expect_equal(dim(iters(ctrl)), c(21,3,50))
  expect_equal(iters(ctrl)[1,,], iters(ctrl)[21,,])
  expect_equal(c(iters(ctrl)[1,'value',1]), c(value[,1]))
})


# MULTIPLE biols and fisheries

fwdControl(
list(year=2012, quant="catch", fishery=c(1,2), value=c(1,5)),
list(year=2012, quant="catch", fishery=c(3), value=c(2))
)

fwdControl(
list(year=2012, quant="catch", fishery=1, value=runif(5)),
list(year=2012, quant="catch", fishery=2, value=runif(5))
)

fwdControl(
data.frame(year=2012, quant="catch", fishery=1:2, value=runif(2))
)
