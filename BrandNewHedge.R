library(Hmisc)
#need to transfer it to another file later
PlotOfFive <- function(dat1, dat2, dat3, dat4, dat5) {
  dat1$V1 <- -dat1$V1
  dat2$V1 <- -dat2$V1
  dat3$V1 <- -dat3$V1
  dat4$V1 <- -dat4$V1
  dat5$V1 <- -dat5$V1
  maxval <- max(dat1$V1, dat2$V1, dat3$V1, dat4$V1, dat5$V1)
  minval <- min(dat1$V1, dat2$V1, dat3$V1, dat4$V1, dat5$V1)
  print(c(minval, maxval))
  plot(dat3$Date, dat3$V1, type = "n", ylim = c(minval, maxval))
  lines(dat1$Date, dat1$V1, col = "blue")
  lines(dat2$Date, dat2$V1, col = "red")
  lines(dat3$Date, dat3$V1, col = "black")
  lines(dat4$Date, dat4$V1, col = "green")
  lines(dat5$Date, dat5$V1, col = "yellow")
  legend("topleft", legend = c("L2_LL4", "L2_LL8", "L2_L22", "L2_LL9", "L2_L1L"), col = c("blue", "red", "black", "green", "yellow"), cex = 1, lty = 1)
}
GetSwapPosesForPortfolio <- function(portfolio1, portfolio2, datestart, dateend, sec1, sec2) {
  deals <- GetDealsForMain(portfolio1, portfolio2, datestart, dateend, sec1, sec2, filtered = FALSE)
  tabdol <- deals$deals
  tabdoltod <- tabdol[grepl("USD000000TOD", Security), ]  
  todres <- tabdoltod[, sum(Volume), by = list(Date)]
  todres
}
GetBrandNewDeals <- function(portfolio1, portfolio2, datestart, dateend, sec1, sec2, commentpattern1, commentpattern2, timestart, timeend) {
  deals <- GetDealsForMain(portfolio1, portfolio2, datestart, dateend, sec1, sec2, filtered = FALSE,
                           commentpattern1 = commentpattern1, commentpattern2 = commentpattern2, timestart = timestart, timeend = timeend)
  tabdol <- deals$deals
  tabfut <- deals$orders
    
  tabdoltom <- tabdol[grepl("USD000UTSTOM", Security), ]  
  tabdoltod <- tabdol[grepl("USD000000TOD", Security), ]  
  
  
list(tom=tabdoltom, 
     tod=tabdoltod, fut=tabfut)
}
NewAnalyzeTodTomDeals <- function(datestart, tab1, tab2) {
  dates <- unique(tab1$Date)
  tab2[, Id := 1:nrow(tab2)]
  tab2[, matched := FALSE]
  swappos <- 0
  swapprof <- 0
  restab <- data.frame(Date = Sys.Date(), Pos = NA, Prof = NA)
  ids <- c()
  for (adate in dates) {
  print(as.Date(adate, origin = "1970-01-01"))
    tab1red <- tab1[Date == adate, ]
	tab2red <- tab2[Date == adate, ]
	voltomatch <- tab1red[, sum(Volume)]
	tab2red[, cv := cumsum(Volume)]
		print(tab1red)
	print(head(tab2red))
print(voltomatch)
	ind <- which.max(abs(abs(tab2red$cv) - abs(voltomatch)) < 0.0001 & tab2red$cv*voltomatch<0)
	if (abs(tab2red$cv[ind] + voltomatch)<0.00001) {
	  tab2[Id %in% tab2red$Id[1:ind], matched := TRUE]
	  tab2red[1:ind, matched := TRUE]
	} else {
	  stop("Shift algorithm does not work! Please try the old algorithm!")
	  tab2[Id %in% tab2red$Id[1:(ind-1)], matched := TRUE]	  
	}
	ids <- c(ids, tab2red$Id[1:ind])
	tab2red <- tab2red[matched == TRUE, ]
	swappos <- swappos + tab2red[, sum(Volume)]
	swapprof <- tab1red[, -sum(1000*Volume*Price) - sum(Commission)] + tab2red[, -sum(1000*Volume*Price) - sum(Commission)]
	restab <- rbind(restab, data.frame(Date = as.Date(adate), Pos = swappos, Prof = swapprof))
	
#	if (adate == as.Date("2016-09-19")) {
#	  print(tab1red)
#	  print(tab2red)
#	}
	
  }
  restab <- na.omit(restab)
 list(restab = tab2[!(Id %in% ids), ], swappos = ifelse(datestart == dates[1], restab$Pos[1], 0), swapprof = sum(restab$Prof))
}
BrandNewFullMatch <- function(tab1, tab2, fullmode = FALSE) {
print("in")
  tab1 <- as.data.table(as.data.frame(tab1))
  tab2 <- as.data.table(as.data.frame(tab2))
  tab1[, digtime := as.numeric(Time)]
  tab1[, digdate := as.numeric(Date)]
  tab2[, digtime := as.numeric(Time)]
  tab2[, digdate := as.numeric(Date)]
  tab2[, id := 1:nrow(tab2)]
  tab1[, id := 1:nrow(tab1)]
  tab1[, partlymatched := FALSE]
  tab2[, matched := 0]
  tab2[, matchedVolume := 0]
  setkey(tab2, "id")
  setkey(tab1, "id")

  twotabsconnection <- data.frame(id1 = numeric(), id2 = numeric())
  globalid <- 1

  for (j in 1:nrow(tab1)) {
    newmatch <- BrandNewMatch(j, tab1, tab2)
    twotabsconnection <- rbind(twotabsconnection, 
                              data.frame(id1 = rep(j, length(newmatch$ids)), 
                                         id2 = newmatch$ids, globalid = rep(globalid, length(newmatch$ids))))
    if (is.na(newmatch$nevyazka)) {
      globalid <- globalid + 1
print("not found")
      next
    }
    if (identical(newmatch$nevyazka, 0)) {
      globalid <- globalid + 1
      tab2[id %in% newmatch$ids, matched := j]
    } else {
      if (length(newmatch$ids) > 1) {
        tab2[id %in% newmatch$ids[1:(length(newmatch$ids) - 1)], matched := j]
      }
      lastid <- newmatch$ids[length(newmatch$ids)]
      vol <- abs(tab1[j, Volume])
      tab2[id == lastid, matchedVolume := matchedVolume + vol]
      if (tab2[id == lastid, matchedVolume == Volume]) {
        globalid <- globalid + 1
        tab2[id == lastid, matched := j]
      } else {
        tab1[j, partlymatched := TRUE]
      }
    }
}

  #setkey(tab2, "matched")
  #names(tab2) <- toupper(names(tab2))
  #ctab <- tab2[tab1, nomatch = 0]
  #ctab <- as.data.table(ctab)
  ctab <- JoinTwoTabsByConnectionTab(tab1, tab2, twotabsconnection)
print(summary(ctab))
  setkey(ctab, "globalid")
  usdvol <- ((ctab[, sum(usd.vol), by = globalid])[, 2, with = FALSE])
  usdprice <- ctab[, sum(usd.vol*usd.price), by = globalid][, 2, with = FALSE]/usdvol
  getFirst <- function(x) {x[1]}
  usdsec <- ctab[, getFirst(usd.security), by = globalid][, 2, with = FALSE]
  sivol <- ctab[, sum(si.vol), by = globalid][, 2, with = FALSE]
  siprice <- ctab[, sum(si.vol*si.price), by = globalid][, 2, with = FALSE]/sivol
  sisec <- ctab[, getFirst(si.security), by = globalid][, 2, with = FALSE]
  usdcommis <- ctab[, getFirst(usd.commission), by = globalid][, 2, with = FALSE]
  sicommis <- ctab[, getFirst(si.commission), by = globalid][, 2, with = FALSE]
  times <- ctab[, getFirst(Time), by = globalid][, 2, with = FALSE]
  restab <- data.table(groupid  = unique(ctab$globalid), Time = as.data.frame(times)[, 1],
                       usd.vol = as.data.frame(usdvol)[, 1], usd.price = as.data.frame(usdprice)[, 1], usd.sec = as.data.frame(usdsec)[, 1],
                       usd.commis = as.data.frame(usdcommis)[, 1],
                       si.vol = as.data.frame(sivol)[, 1], si.price = as.data.frame(siprice)[, 1], si.sec = as.data.frame(sisec)[, 1],
                       si.commis = as.data.frame(sicommis)[, 1])
print(summary(restab))
#  newvals <- aggregate(ctab$id, list(ctab$VOLUME*ctab$PRICE), FUN = sum)
#  newvals2 <- aggregate(ctab$id, list(ctab$VOLUME), FUN = sum)
#data.frame(Time = ctab$Time, id = ctab$id, usd.vol = ctab$Volume, usd.direction = ctab$Direction,
# usd.price = ctab$Price, usd.security = ctab$security, 
#  si.vol = ctab$VOLUME, si.direction = ctab$DIRECTION, si.price = newvals[, 2]/newval2[, 2],
#  si.security = ctab$SECURITY, partlymatched = ctab$partlymatched)

if (fullmode == FALSE) {
  return(res = restab)
} else {
  names(tab2) <- capitalize(tolower(names(tab2)))
print(names(tab2))
print(summary(ctab$si.id))
  tab2 <- tab2[!(Id %in% unique(ctab$si.id)),]
  tab2[, id := 1:nrow(tab2)]
  return(list(res = restab, tab2 = tab2))
}
}
BrandNewMatch <- function(j, tab1, tab2) {
  tab2 <- as.data.table(as.data.frame(tab2))
  vol <- abs(tab1$Volume[j])
  newdigtime <- tab1$digtime[j]
  newdigdate <- tab1$digdate[j]
  dir <- tab1$Direction[j]
  tab2[, neworder := abs(digtime - newdigtime)]
  tab2 <- tab2[Direction != dir & digdate == newdigdate & neworder < 60, ]
  tab2 <- tab2[Direction != dir & digdate == newdigdate & matched == 0 & neworder < 60, ]
  if (nrow(tab2) == 0) {
    return(list(nevyazka = NA))
  }
  setkey(tab2, neworder)
  tab2[, cumvol := cumsum(abs(Volume) - matchedVolume)]
  newind <- which.max(tab2$cumvol >= vol)
list(ids = tab2[1:newind, id], nevyazka = tab2[newind, cumvol] - vol)
}
JoinTwoTabsByConnectionTab <- function(tab1, tab2, twotabsconnection) {
  names(tab2) <- toupper(names(tab2))
  ctab <- cbind(globalid = twotabsconnection$globalid, tab1[twotabsconnection$id1, ], tab2[twotabsconnection$id2, ])
restab <- data.table(globalid = ctab$globalid, Time = ctab$Time, id = ctab$id, usd.vol = ctab$Volume, usd.direction = ctab$Direction,
   usd.price = ctab$Price, usd.security = ctab$Security, usd.commission = ctab$Commission, usd.id = ctab$id,
    si.vol = ctab$VOLUME, si.direction = ctab$DIRECTION, si.price = ctab$PRICE,
    si.security = ctab$SECURITY, si.commission = ctab$COMMISSION, si.id = ctab$ID)
  restab[abs(usd.vol) > abs(si.vol), usd.vol := sign(usd.vol)*abs(si.vol)]
  restab[abs(usd.vol) < abs(si.vol), si.vol := sign(si.vol)*abs(usd.vol)]
}