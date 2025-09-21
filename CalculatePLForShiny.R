library(RODBC)
library(data.table)
library(zoo)
source("C:\\Saule\\Comparison.R")
source("C:\\Saule\\BrandNewHedge.R")

options(stringsAsFactors = FALSE)
options(digits.secs = 3)
origin <- "1970-01-01"

Sys.setenv(TZ = "GMT")
Sys.setlocale(,"ru_RU")

listofassets1 <- list("NA" = 1, "USD000UTSTOM@CETS" = 2, "USD000000TOD@CETS" = 2.1,
                               "EUR_RUB__TOM@CETS" = 5,
                               "SBER@TQBR" = 8,
                               "GAZP@TQBR" = 11,
                               "LKOH@TQBR" = 14, 
                               "VTBR@TQBR" = 17,
                               "SBERP@TQBR" = 17.1,
                               "ROSN@TQBR" = 17.2,
                               "GMKN@TQBR" = 17.3,
                               "MXM6@FORTS" = 20, "MXU6@FORTS" = 21, "MXZ6@FORTS" = 21.5,
                               "MMM6@FORTS" = 22, "MMU6@FORTS" = 23, "MMZ6@FORTS" = 23.5,
                               "RIM6@FORTS" = 24, "RIU6@FORTS" = 25, "RIZ6@FORTS" = 25.5)
listofassets2 <- list("NA" = 1, "SI@FORTS" = 0, "EU@FORTS" = -1,
                               "SR@FORTS" = 0.1, "GZ@FORTS" = 0.2,
                               "LK@FORTS" = 0.3, "VB@FORTS" = 0.4,
                               "GM@FORTS" = 0.5, "RN@FORTS" = 0.6,
                               "SP@FORTS" = 0.7,
                               "SIM6@FORTS" = 3, "SIU6@FORTS" = 4, 
                               "EUM6@FORTS" = 6, "EUU6@FORTS" = 7,
                               "SRM6@FORTS" = 9, "SRU6@FORTS" = 10,
                               "GZM6@FORTS" = 12, "GZU6@FORTS" = 13,
                               "LKM6@FORTS" = 15, "LKU6@FORTS" = 16,
                               "VBM6@FORTS" = 18, "VBU6@FORTS" = 19,
                               "MXM6@FORTS" = 20, "MXU6@FORTS" = 21, "MXZ6@FORTS" = 21.5,
                               "MMM6@FORTS" = 22, "MMU6@FORTS" = 23, "MMZ6@FORTS" = 23.5,
                               "RIM6@FORTS" = 24, "RIU6@FORTS" = 25, "RIZ6@FORTS" = 25.5)
MyDateTransform <- function(adate) {
  gsub("-", "_", adate)
}
GetCurrentQuotesUp2 <- function(adate, sec1, sec2, atime = NA) {
  tabquotes <- try(fread(paste0("Z:\\Data\\Reports\\VolumeSpreads\\", MyDateTransform(adate), ".csv"), na.strings = c("-1", "NA"), sep = ";"))
  print(tail(tabquotes))
  if (class(tabquotes) == "try-error") {
    return(data.frame(Time = numeric(), dol.bid = numeric(), dol.ask = numeric(),
           si.bid = numeric(), si.ask = numeric()))
  }
  sec1 <- substr(sec1, 1, regexpr("@", sec1)-1)
  sec2 <- substr(sec2, 1, regexpr("@", sec2)-1)
  tabquotes1 <- paste0(readLines(paste0("Z:\\Data\\Reports\\VolumeSpreads\\", MyDateTransform(adate), ".csv"), n = 1), ';Fake')
  mynames <- strsplit(tabquotes1, ";")[[1]]
  print(sec1)
  print(sec2)
  print(mynames)
  names(tabquotes) <- mynames
  if (!(grepl(sec1, tabquotes1) & grepl(sec2, tabquotes1))) {
   return(data.frame(Time = numeric(), dol.bid = numeric(), dol.ask = numeric(),
           si.bid = numeric(), si.ask = numeric()))
  }
  print(c("Time", mynames[grep(sec1, mynames)][1:2], mynames[grep(sec2, mynames)][1:2]))
  #ggg <- tabquotes[, c("Time", mynames[grep(sec1, mynames)][1:2], mynames[grep(sec2, mynames)][1:2]), with = FALSE]
  #print(ggg)
  tabquotes <- na.omit(tabquotes[, c("Time", mynames[grep(sec1, mynames)][1:2], mynames[grep(sec2, mynames)][1:2]), with = FALSE])
  tabquotes <- as.data.frame(tabquotes)
  tabquotes <- tabquotes[tabquotes[, 2] > 0 &
                        tabquotes[, 3] > 0 &
						tabquotes[, 4] > 0 &
						tabquotes[, 5] > 0, ]
  if (nrow(tabquotes) == 0) {
    return(data.frame(Time = numeric(), dol.bid = numeric(), dol.ask = numeric(),
           si.bid = numeric(), si.ask = numeric()))
  }
  if (!is.na(atime)) {
    tabquotes[, 6] <- as.POSIXct(paste(adate, tabquotes[, 1]))
    tabquotes <- tabquotes[tabquotes[, 6] <= atime, ]
  }
  tabquotes <- tabquotes[nrow(tabquotes), ]
  data.frame(Time = as.POSIXct(paste(adate, tabquotes[1, 1])),
           dol.bid = tabquotes[1, 3], dol.ask = tabquotes[1, 2],
           si.bid = tabquotes[1, 5], si.ask = tabquotes[1, 4])
}
GetCurrentQuotesTriplet <- function(adate, sec1, sec2, sec3, atime) {
  tabquotes <- try(fread(paste0("Z:\\Data\\Reports\\VolumeSpreads\\", MyDateTransform(adate), ".csv"), na.strings = "-1"))
  if (class(tabquotes) == "try-error") {
    return(data.frame(Time = numeric(), mix.bid = numeric(), mix.ask = numeric(),
           rts.bid = numeric(), rts.ask = numeric(), si.bid = numeric(), si.ask = numeric()))
  }
  if (ncol(tabquotes)<25) {
    return(data.frame(Time = numeric(), mix.bid = numeric(), mix.ask = numeric(),
           rts.bid = numeric(), rts.ask = numeric(), si.bid = numeric(), si.ask = numeric())) 
  }
  if (grepl("MX", sec1) & grepl("RI", sec2)) {
    indices <- c(1, 23, 22, 25, 24, 3, 2)
  } else if (grepl("MM", sec1) & grepl("RI", sec2)) {
    indices <- c(1, 21, 20, 25, 24, 3, 2)
  }
  tabquotes <- as.data.frame(tabquotes)
  for (i in indices[2:5]) {
    tabquotes[tabquotes[, i] == -1, i] <- NA
  }
  tabquotes <- na.omit(tabquotes[, indices])
  if (!is.na(atime)) {
    tabquotes[, 8] <- as.POSIXct(paste(adate, tabquotes[, 1]))
    tabquotes <- tabquotes[tabquotes[, 8] <= atime, ]
  }
  tabquotes <- as.data.frame(tabquotes[nrow(tabquotes), ])
  data.frame(Time = as.POSIXct(paste(adate, tabquotes[1, 1])),
           mix.bid = tabquotes[1, 2], mix.ask = tabquotes[1, 3],
		   rts.bid = tabquotes[1, 4], rts.ask = tabquotes[1, 5],
           si.bid = tabquotes[1, 6], si.ask = tabquotes[1, 7])

}
GetCurrentQuotesUp <- function(adate, sec1, sec2, atime = NA) {
  tabquotes <- try(fread(paste0("Z:\\Data\\Reports\\VolumeSpreads\\", MyDateTransform(adate), ".csv"), na.strings = "-1"))
  if (class(tabquotes) == "try-error") {
    return(data.frame(Time = numeric(), dol.bid = numeric(), dol.ask = numeric(),
           si.bid = numeric(), si.ask = numeric()))
  }
  tabquotes <- as.data.frame(tabquotes)
  if (sec1 == "SBER@TQBR") {
    indices <- c(1, 19, 18, 15, 14)
  } else if (sec1 == "USD000UTSTOM@CETS") {
    indices <- c(1, 7, 6, 3, 2)
  } else if (grepl("MX", sec1) & grepl("MM", sec2)) {
    indices <- c(1, 23, 22, 21, 20)
  } else if (grepl("MM", sec1) & grepl("MX", sec2)) {
    indices <- c(1, 21, 20, 23, 22)
  }
  for (i in indices[2:5]) {
    tabquotes[tabquotes[, i] == -1, i] <- NA
  }
  tabquotes <- na.omit(tabquotes[, indices])
  if (!is.na(atime)) {
    tabquotes[, 6] <- as.POSIXct(paste(adate, tabquotes[, 1]))
    tabquotes <- tabquotes[tabquotes[, 6] <= atime, ]
  }
  tabquotes <- tabquotes[nrow(tabquotes), ]
data.frame(Time = as.POSIXct(paste(adate, tabquotes[1, 1])),
           dol.bid = tabquotes[1, 2], dol.ask = tabquotes[1, 3],
           si.bid = tabquotes[1, 4], si.ask = tabquotes[1, 5])
}
GetCurrentQuotes <- function(adate) {
  tabquotes <- try(fread(paste0("Z:\\Data\\Reports\\VolumeSpreads\\", MyDateTransform(adate), ".csv"), na.strings = "-1"))
  if (class(tabquotes) == "try-error") {
    return(data.frame(Time = numeric(), dol.bid = numeric(), dol.ask = numeric(),
           si.bid = numeric(), si.ask = numeric()))
  }
  tabquotes <- as.data.frame(tabquotes)
  for (i in c(7, 6, 3, 2)) {
    tabquotes[tabquotes[, i] == -1, i] <- NA
  }
  tabquotes <- na.omit(tabquotes[, c(1, 7, 6, 3, 2)])
  tabquotes <- tabquotes[nrow(tabquotes), ]
data.frame(Time = as.POSIXct(paste(adate, tabquotes[1, 1])),
           dol.bid = tabquotes[1, 2], dol.ask = tabquotes[1, 3],
           si.bid = tabquotes[1, 4], si.ask = tabquotes[1, 5])
}
MainSlippageCalc <- function(datestart, dateend, Sec1, Sec2, port1, port2, commentpattern1 = "", commentpattern2 = "", timestart, timeend) {
  Sec1 <- names(listofassets1[listofassets1 == Sec1])
  Sec2 <- names(listofassets2[listofassets2 == Sec2])
  if (grepl("MX", Sec1) | grepl("MM", Sec1)) {port1 <- port2}
  deals <- GetDealsForMain(port1, port2, datestart, dateend, Sec1, Sec2, filtered = FALSE, 
                           commentpattern1 = commentpattern1, commentpattern2 = commentpattern2, timestart = timestart, timeend = timeend)
  
  if (grepl("MM", Sec1)) {len <- 6} else {len <- 5}
  slipstrut <- CalculateSlippageInWar(deals$orders, len)
  res <- CalculateAggrSlipInfo(slipstrut)
  res$Date <- as.character(as.Date(res$Date))
  res <- rbind(res, data.frame(
              Date = "ALL",
			  WeightedSlippage = slipstrut[, sum(abs(volume)*slippage)/sum(abs(volume))],
			  MeanSlippage = slipstrut[, mean(slippage)],
			  Volume = slipstrut[, sum(abs(volume))],
			  NumberOfDeals = nrow(slipstrut),
			  MaxPos = slipstrut[, max(maxpos)]
			  ))
  
  if (grepl("MX", Sec1)) {
    res$WeightedSlippage <- res$WeightedSlippage/0.05
	res$MeanSlippage <- res$MeanSlippage/0.05
  }
  if (grepl("MM", Sec1)) {
    res$WeightedSlippage <- res$WeightedSlippage/25
	res$MeanSlippage <- res$MeanSlippage/25
  }
res
}
CalculateSlippageInWar <- function(deals, len = 5) {
  slipstrut <- data.table(Price = numeric(nrow(deals)))
  slipstrut$price <- deals$Price
  slipstrut$Date <- deals$Date
  slipstrut$idealprice <- as.numeric(substr(deals$Comment, 1, len))
  slipstrut$slippage <- ifelse(deals$Direction == "Sell", slipstrut$idealprice - slipstrut$price, slipstrut$price - slipstrut$idealprice)
  slipstrut$volume <- deals$Volume
  slipstrut$Time <- deals$Time
  slipstrut$maxpos <- cummax(abs(cumsum(deals$Volume)))
na.omit(slipstrut)
}
CalculateAggrSlipInfo <- function(slipstrut) {
  dates <- unique(slipstrut$Date)
  setkey(slipstrut, Date)
  volsum <- as.data.frame(slipstrut[, sum(abs(volume)), by = Date])
  slipvolsum <- as.data.frame(slipstrut[, sum(abs(volume)*slippage), by = Date])
  dealscount <- as.data.frame(slipstrut[, length(volume), by = Date])
  slipmean <- as.data.frame(slipstrut[, mean(slippage), by = Date])
  slipmaxpos <- as.data.frame(slipstrut[, max(maxpos), by = Date])
data.frame(Date = dates, WeightedSlippage = slipvolsum[, 2]/volsum[, 2], MeanSlippage = slipmean[, 2],
           Volume = volsum[, 2], NumberOfDeals = dealscount[, 2], MaxPos = slipmaxpos[, 2])
}
MainGetDealsTab <- function(control, datestart, dateend, Sec1, Sec2, port1, port2, commentpattern1 = "", commentpattern2 = "", timestart, timeend) {
  Sec1 <- names(listofassets1[listofassets1 == Sec1])
  Sec2 <- names(listofassets2[listofassets2 == Sec2])

print(Sec1)
print(Sec2)

  filtered <- TRUE
  if (Sec1 %in% c("USD000UTSTOM@CETS", "EUR_RUB__TOM@CETS")) {
    filtered <- FALSE
    eps <- NA
    mod <- 1000
  } else {
    eps <- 10
    mod <- 100
  }

  if ((grepl("MM", Sec1) | grepl("MX", Sec1)) & grepl("RI", Sec2)) {
    Sec3 <- paste0("SI", substr(Sec1, 3, 4), "@FORTS")
    deals <- GetDealsForMainTriplet(port2, datestart, dateend, Sec1, Sec2, Sec3, timestart, timeend, commentpattern = commentpattern1)
	largedeals <- rbind(deals$deals1, deals$deals2, deals$deals3)
    setkey(largedeals, "Time")
    largedeals$Time <- as.character(as.POSIXct(largedeals$Time))
    largedeals$Date <- as.character(as.Date(largedeals$Date))
    return(as.data.frame(largedeals))
  } else {
    deals <- GetDealsForMain(port1, port2, datestart, dateend, Sec1, Sec2, filtered = filtered, 
                           commentpattern1 = commentpattern1, commentpattern2 = commentpattern2, timestart = timestart, timeend = timeend)
    if (!is.na(eps)) {
      deals <- list(deals = deals$orders, orders = deals$deals)
    }
    if (as.numeric(control) == 1) {
      largedeals <- rbind(deals$deals, deals$orders)
      setkey(largedeals, "Time")
      largedeals$Time <- as.character(as.POSIXct(largedeals$Time))
      largedeals$Date <- as.character(as.Date(largedeals$Date))
      return(as.data.frame(largedeals))
    } else {   
      res <- PrepareDealsFromBase(deals, eps = eps, mod = mod)
      setkey(res, "Time")
      res <- as.data.frame(res)
      res$Time <- as.character(as.POSIXct(res$Time))
      res$Date <- as.character(as.Date(res$Date))
      return(res)
    }
  }
  
}
PrepareDealsFromBase <- function(dat, mod = 1000, eps = NA) {
#  mod <- num2/num1
#  if (mod != 1000) {
#    weights <- c(100, 10)
#  }
  if (is.na(eps)) {
    deals <- HedgeComparison2(dat)
  } else {
    deals <- HedgeComparison2(dat, eps = eps)
  }
  mtab <- GetHedgeDiff(dat, deals)
  mtab <- mtab$tab
  if (is.na(eps)) {
    res <- data.frame(Date = mtab$Date, Time = mtab$Time, spotprice = mtab$Price, futprice = mtab$price,
            Side = mtab$Side, Volume = mtab$Volume, diff = mtab$price - mod*mtab$Price)
  } else {
    res <- data.frame(Date = mtab$date, Time = mtab$time, spotprice = mtab$price, futprice = mtab$Price,
            Side = mtab$side, Volume = mtab$volume, diff = mtab$Price - mod*mtab$price)
  }

  res$pos <- cumsum(-res$Volume)
#data.table(usd.Time = mtab$Time, usd.Security = mtab$Security, usd.Volume = mtab$Volume,
#           usd.Price = res$spotprice, usd.Direction = mtab$Side, usd.Date = mtab$Date,
#           usd.hedgeid = mtab$hedgeid, usd.hedgeidmin = mtab$hedgeidmin,
#           si.Time = mtab$time, si.Security = mtab$security, si.Volume = mtab$volume,
#           si.Price = res$futprice, si.Direction = mtab$side, si.Date = mtab$date,
#           si.id = mtab$id, diff = res$diff, stavka = res$futprice/mod - res$spotprice,
#           deltatime = as.numeric(mtab$time) - as.numeric(mtab$Time))
data.table(Time = mtab$Time,
           stavka = res$futprice/mod - res$spotprice, 
           usd.Security = mtab$Security, usd.Volume = mtab$Volume, usd.Price = res$spotprice, usd.Direction = mtab$Side,
           si.Security = mtab$security, si.Volume = mtab$volume, si.Price = res$futprice, si.Direction = mtab$side,
           deltatime = as.numeric(mtab$time) - as.numeric(mtab$Time),
           Date = mtab$Date
           )
}
MainPlCalc <- function(datestart, dateend, Sec1, Sec2, RadChoice, stavka, pos, port1, port2, 
                       commentpattern1 = "", commentpattern2 = "", bank = 0) {
  Sec11 <- names(listofassets1[listofassets1 == Sec1])
  Sec21 <- names(listofassets2[listofassets2 == Sec2])
  
  print(Sec11)
  print(Sec21)
  if ((grepl("MX", Sec11) | grepl("MM", Sec11)) & grepl("RI", Sec21)) {
    MainPlCalcMod(datestart, dateend, Sec1, Sec2, RadChoice, stavka, pos, port1, port2, 
                       commentpattern1 = commentpattern1, commentpattern2 = commentpattern2, bank = bank, timestart =  "00:00:00",
					   timeend  = "23:59:59", noclose = FALSE) 
  } else {
    Sec1 <- Sec11
    Sec2 <- Sec21
    deals <- GetDealsForMain(port1, port2, datestart, dateend, Sec1, Sec2, commentpattern1 = commentpattern1, commentpattern2 = commentpattern2)
    hres <- AnalysisWarDeals(deals$deals, deals$orders, datestart, dateend, RadChoice, stavka, pos)
    PlotAnalysis(hres)
  }
}
GetPriceInfoByFile <- function(tab, secname) {
  ah <- tab[Id == secname, as.numeric(gsub(",", ".", StepPrice))/as.numeric(gsub(",", ".", PriceStep))]
}
GetSecFileByDate <- function(dateend) {
  for (i in 1:365) {
    try({tab <- fread(paste0("Z:\\Data\\SecuritiesInfo\\", gsub("-", "_", dateend), ".securities.txt")); return(tab)})
	dateend <- as.Date(dateend - 1)
  }
  if (i >= 365) {stop("No information about price steps!")}
}
MainPlCalcMod <- function(datestart, dateend, Sec1, Sec2, RadChoice, stavka, pos, port1, port2, 
                       commentpattern1 = "", commentpattern2 = "", bank = 0, timestart, timeend, numofcreditdays, creditstavka, noclose = TRUE) {
print(Sec1)
  Sec1 <- names(listofassets1[listofassets1 == Sec1])
  Sec2 <- names(listofassets2[listofassets2 == Sec2])
print(Sec1)
  if (Sec1 == "USD000UTSTOM@CETS" | Sec1 == "USD000000TOD@CETS" | Sec1 == "EUR_RUB__TOM@CETS") {
    dat <- GetBrandNewDeals(port1, port2, datestart, dateend, Sec1, Sec2, commentpattern1 = commentpattern1, commentpattern2 = commentpattern2,
                           timestart = timestart, timeend = timeend)
    tabdoltom <- dat$tom
    tabdoltod <- dat$tod
    tabfut <- dat$fut
	
	if (Sec1 == "USD000000TOD@CETS") {
	  tabdoltom <- tabdoltod
	  tabdoltod <- data.frame()
	}
	
    if (nrow(tabdoltod) > 0) {
      #res <- BrandNewFullMatch(tabdoltod, tabdoltom, fullmode = TRUE)
      #swaptab <- res$res
      #tabdol <- res$tab2 
	  #swapres <- AnalyzeTodTomDeals(swaptab, datestart)
	  tabred <- tabdoltod[Date == datestart, ]
	  swapres <- list(posstart = tabred[, -sum(Volume)], swapprofit = NA)
	  #swapres <- NewAnalyzeTodTomDeals(datestart, dat$tod, dat$tom)
	   #tabdol <- swapres$restab
	   #swapres <- list(posstart = swapres$swappos, swapprofit = swapres$swapprof)
	   tabdol <- rbind(tabdoltom, tabdoltod)
	   setkey(tabdol, "Time")
    } else {
      tabdol <- tabdoltom
      swapres <- list(posstart = 0,swapprofit = 0)
    }
    tabdol <- tabdol[Time >= as.POSIXct(paste(as.character(datestart), timestart)) & Time <= as.POSIXct(paste(as.character(dateend), timeend)), ]
    tabfut <- tabfut[Time >= as.POSIXct(paste(as.character(datestart), timestart)) & Time <= as.POSIXct(paste(as.character(dateend), timeend)), ]
    tabquotes <- GetCurrentQuotesUp2(dateend, Sec1, "SI@FORTS", as.POSIXct(paste(dateend, timeend)))
    if (nrow(tabquotes) > 0) {
      noclose <- TRUE
    } else {
      noclose <- FALSE
    }
		
    hres <- AnalysisWarDeals(tabdol, tabfut, datestart, dateend, RadChoice, stavka, swapres$posstart, noclose = noclose)
    if (nrow(tabquotes)>0) {
      posdol <- hres$finposprev[1]
      possi <- hres$finposprev[2]
      hres$plbyquotes <- 1000*ifelse(posdol>=0, tabquotes$dol.bid[nrow(tabquotes)]*abs(posdol), -tabquotes$dol.ask[nrow(tabquotes)]*abs(posdol)) +
                       ifelse(possi>=0, tabquotes$si.bid[nrow(tabquotes)]*abs(possi), -tabquotes$si.ask[nrow(tabquotes)]*abs(possi))
      hres$quotetime <- tabquotes$Time[nrow(tabquotes)]
      hres$stavka <- ifelse(possi>=0, tabquotes$si.bid[nrow(tabquotes)], tabquotes$si.ask[nrow(tabquotes)])/1000 -
                    ifelse(posdol>=0, tabquotes$dol.bid[nrow(tabquotes)], tabquotes$dol.ask[nrow(tabquotes)])
    }
    timelen <- 1 + dateend - datestart
    if (timelen <= 0) {
      bank <- 0
    }
    PlotAnalysisWithSwaps(hres, swapres$swapprofit, bank = bank, timelen = timelen, swapres$posstart, numofcreditdays=numofcreditdays, creditstavka=creditstavka)
 } else if (grepl("RI", Sec2)) {
   Sec3 <- paste0("SI", substr(Sec1, 3, 4), "@FORTS")
 
   dat <- GetDealsForMainTriplet(port2, datestart, dateend, Sec1, Sec2, Sec3, timestart, timeend, commentpattern = commentpattern1)
   
   #return(dat)
   
   tabmix <- dat$deals1
   tabrts <- dat$deals2
   tabsi <- dat$deals3   
   afile <- GetSecFileByDate(dateend)
      
   mixkef <- GetPriceInfoByFile(afile, Sec1)
   rtskef <- GetPriceInfoByFile(afile, Sec2)
   sikef <- GetPriceInfoByFile(afile, Sec3)
     
   tabmix[, Price := Price*mixkef]
   tabrts[, Price := Price*rtskef]
   tabsi[, Price := Price*sikef]
   tabquotes <- GetCurrentQuotesTriplet(dateend, Sec1, Sec2, Sec3, as.POSIXct(paste(dateend, timeend)))
   if (nrow(tabquotes) == 0) {noclose <- FALSE}# else {noclose <- TRUE}
 #  noclose <- FALSE
   
   pos1 <- tabmix[, sum(Volume)]
   pos2 <- tabrts[, sum(Volume)]
   pos3 <- tabsi[, sum(Volume)]
   if (noclose) {
     dirtyprof1 <- tabmix[, -sum(Price*Volume)] + abs(pos1)*mixkef*ifelse(pos1>0, tabquotes$mix.bid[1], -tabquotes$mix.ask[1]) 
     dirtyprof2 <- tabrts[, -sum(Price*Volume)] + abs(pos2)*rtskef*ifelse(pos2>0, tabquotes$rts.bid[1], -tabquotes$rts.ask[1])
     dirtyprof3 <- tabsi[, -sum(Price*Volume)] + abs(pos3)*sikef*ifelse(pos3>0, tabquotes$si.bid[1], -tabquotes$si.ask[1]) 
	 mytime <- tabquotes$Time[1]
   } else {
     dirtyprof1 <- tabmix[, -sum(Price*Volume)] + abs(pos1)*ifelse(pos1>0, tabmix$Price[nrow(tabmix)], -tabmix$Price[nrow(tabmix)]) 
     dirtyprof2 <- tabrts[, -sum(Price*Volume)] + abs(pos2)*ifelse(pos2>0, tabrts$Price[nrow(tabrts)], -tabrts$Price[nrow(tabrts)])
     dirtyprof3 <- tabsi[, -sum(Price*Volume)] + abs(pos3)*ifelse(pos3>0, tabsi$Price[nrow(tabsi)], -tabsi$Price[nrow(tabsi)])   
	 mytime <- max(tabmix$Time, tabrts$Time, tabsi$Time)
   }
 #  print(c(abs(pos1)*mixkef*ifelse(pos1>0, tabquotes$mix.bid[1], -tabquotes$mix.ask[1]),
 #  abs(pos2)*rtskef*ifelse(pos2>0, tabquotes$rts.bid[1], -tabquotes$rts.ask[1]),
 #  abs(pos3)*sikef*ifelse(pos3>0, tabquotes$si.bid[1], -tabquotes$si.ask[1])))
 #  print(c(abs(pos1)*ifelse(pos1>0, tabmix$Price[nrow(tabmix)], -tabmix$Price[nrow(tabmix)]),
 #  abs(pos2)*ifelse(pos2>0, tabrts$Price[nrow(tabrts)], -tabrts$Price[nrow(tabrts)]),
 #  abs(pos3)*ifelse(pos3>0, tabsi$Price[nrow(tabsi)], -tabsi$Price[nrow(tabsi)])))
   pureprof1 <- dirtyprof1 - tabmix[, sum(Commission)]
   pureprof2 <- dirtyprof2 - tabrts[, sum(Commission)]
   pureprof3 <- dirtyprof3 - tabsi[, sum(Commission)]
      
   PlotAnalysisTriplet(sec1 = Sec1, sec2 = Sec2, sec3 = Sec3, prof = dirtyprof1 + dirtyprof2 + dirtyprof3,
                       fullprof = pureprof1 + pureprof2 + pureprof3,
					   pos1, pos2, pos3,
					   num1 = nrow(tabmix), num2 = nrow(tabrts), num3 = nrow(tabsi),
					   num4 = nrow(tabmix[Direction == "Sell", ]), num5 = nrow(tabmix[Direction == "Buy", ]),
                       mytime, noclose, bank, as.numeric(dateend) - as.numeric(datestart) + 1, rtskef)
   
 } else if (Sec1 %in% c("MXZ6@FORTS", "MMZ6@FORTS")) {
   dat <- GetDealsForMain(port2, port2, datestart, dateend, Sec1, Sec2, timestart = timestart, timeend = timeend)
   #return(dat)
   tabdol <- dat$deals
   tabsi <- dat$orders
   tabquotes <- GetCurrentQuotesUp2(dateend, Sec1, Sec2, as.POSIXct(paste(dateend, timeend)))
   if (nrow(tabquotes) > 0) {
      noclose <- TRUE
   } else {
      noclose <- FALSE
   }
   if (Sec1 == "MXZ6@FORTS") {
     tabquotes$si.bid[1] <- tabquotes$si.bid[1]*10
	 tabquotes$si.ask[1] <- tabquotes$si.ask[1]*10
	 PriceBidFirst <- tabquotes$dol.bid[1]
	 PriceAskFirst <- tabquotes$dol.ask[1]
	 PriceBidSecond <- tabquotes$si.bid[1]
	 PriceAskSecond <- tabquotes$si.ask[1]
   } else {
     tabquotes$dol.bid[1] <- tabquotes$dol.bid[1]*10
	 tabquotes$dol.ask[1] <- tabquotes$dol.ask[1]*10
	 PriceBidFirst <- tabquotes$dol.bid[1]
	 PriceAskFirst <- tabquotes$dol.ask[1]
	 PriceBidSecond <- tabquotes$si.bid[1]
	 PriceAskSecond <- tabquotes$si.ask[1]
   }
   
   pos1 <- tabdol[, sum(Volume)]
   pos2 <- tabsi[, sum(Volume)]
   dirtyprof1 <- tabdol[, -sum(Price*Volume)] + abs(pos1)*ifelse(pos1>0, PriceBidFirst, -PriceAskFirst) 
   dirtyprof2 <- tabsi[, -sum(Price*Volume)] + abs(pos2)*ifelse(pos2>0, PriceBidSecond, -PriceAskSecond)
   pureprof1 <- dirtyprof1 - tabdol[, sum(Commission)]
   pureprof2 <- dirtyprof2 - tabsi[, sum(Commission)]
   PlotAnalysisMMVB(sec1 = Sec1, sec2 = Sec2, pos1 = pos1, pos2 = pos2, prof1 = dirtyprof1, prof2 = dirtyprof2, pureprof1 = pureprof1, pureprof2 = pureprof2, 
                    num1 = nrow(tabdol[Direction == "Sell", ]), num2 = nrow(tabdol[Direction == "Buy", ]),
                    num3 = nrow(tabsi[Direction == "Sell", ]), num4 = nrow(tabsi[Direction == "Buy", ]),					
					tabquotes$Time[1])
 } else {
   dat <- GetDealsForMain(port1, port2, datestart, dateend, Sec1, Sec2, timestart = timestart, timeend = timeend)
   tabdol <- dat$deals
   tabsi <- dat$orders

   tabswap <- dat$swaps
   mod <- GetModByInstr(Sec1)/10
   tabdol[, Price := Price*mod]
   swapstrut <- GetSwapPos(tabdol, tabswap)

   if (nrow(tabswap) > 0) {
     tabdolzero <- tabdol[Time %in% unique(tabswap$Time), ]
     tabdol <- tabdol[!(Time %in% unique(tabswap$Time))]
     tabdol[, id := 1:nrow(tabdol)]
     swapstrut$prof <- tabdolzero[, -sum(Volume*Price+Commission)]
   } else {
     swapstrut$prof <- 0
   }

   tabquotes <- GetCurrentQuotesUp2(dateend, Sec1, Sec2, as.POSIXct(paste(dateend, timeend)))
   if (nrow(tabquotes) > 0) {
      noclose <- TRUE
   } else {
      noclose <- FALSE
   }

   if (timestart != "00:00:00") {
     swapstrut$pos <- 0
   }

   hres <- AnalysisWarDealsStocks(tabdol, tabsi, datestart, dateend, swapstrut$pos, noclose)
   if (nrow(tabquotes)>0) {
      posdol <- hres$posprev[1]
      possi <- hres$posprev[2]
      hres$plbyquotes <- ifelse(posdol>=0, tabquotes$dol.bid[nrow(tabquotes)]*abs(posdol)*mod, -mod*tabquotes$dol.ask[nrow(tabquotes)]*abs(posdol)) +
                       ifelse(possi>=0, tabquotes$si.bid[nrow(tabquotes)]*abs(possi), -tabquotes$si.ask[nrow(tabquotes)]*abs(possi))
      hres$quotetime <- tabquotes$Time[nrow(tabquotes)]
    }
   timelen <- min(as.numeric(dateend) - as.numeric(datestart), 1)
   PlotAnalysisWithStocks(hres, swapstrut, bank = bank, timelen = timelen)
 }
}
GetSwapPos <- function(tabdol, tabswap) {
  if (nrow(tabswap) == 0) {
    return(data.frame(pos = 0, date = as.Date("1970-01-01")))
  }
  dates <- unique(tabdol$Date)
  if (length(dates) < 2) {
   return(data.frame(pos = 0, date = as.Date("1970-01-01")))    
  }
  swapdate <- dates[2]
  swappos <- tabswap[Date == swapdate, sum(Volume)]
  return(data.frame(pos = -swappos, date = swapdate))
}
MainPlCalcModFull <- function(datestart, dateend, Sec1, Sec2, RadChoice, stavka, pos, port1, port2, 
                       commentpattern1 = "", commentpattern2 = "") {
  Sec1 <- names(listofassets1[listofassets1 == Sec1])
  Sec2 <- names(listofassets2[listofassets2 == Sec2])
  dat <- GetBrandNewDeals(port1, port2, datestart, dateend, Sec1, Sec2, commentpattern1 = commentpattern1, commentpattern2 = commentpattern2)
  tabdoltom <- dat$tom
  tabdoltod <- dat$tod
  tabfut <- dat$fut

  if (nrow(tabdoltod) > 0) {
    res <- BrandNewFullMatch(tabdoltod, tabdoltom, fullmode = TRUE)
    print("out")
    swaptab <- res$res
    tabdol <- res$tab2 
    swapres <- AnalyzeTodTomDeals(swaptab, datestart)
    print(swapres)
    res2 <- BrandNewFullMatch(tabdol, tabfut, fullmode = FALSE)
    print("dollar")
    print(sum(tabdol$Volume))
    print("fut")
    print(sum(tabfut$Volume))
    print("combo")
    print(sum(res2$usd.vol))
    print(sum(res2$si.vol)) 
    print(names(res2))
    res <- AnalyzeWithClassification(res2, tabdol, tabfut)
    res$swapres <- swapres
PlotAnalyzeWithClassification(res)
###res2
  }
}
PlotAnalyzeWithClassification <- function(res) {
  plot(c(0, 1), c(0, 1), ann = FALSE, bty = 'n', type = "n", xaxt = "n", yaxt = "n")
print(res)
  #total statistics
  if (sum(res$truetotalprofit) + res$swapres$swapprofit <= 0) {
    acol <- "red"
  } else {
    acol <- "green"
  }
  text(x = 0.1, y = 0.95, paste0("Прибыль"), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.7, y = 0.95, round(sum(res$truetotalprofit) + res$swapres$swapprofit), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.1, y = 0.9, "Прибыль от свопов",  cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.7, y = 0.9, round(res$swapres$swapprofit),  cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.1, y = 0.85, paste0("Прибыль без свопов"), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.7, y = 0.85, round(sum(res$truetotalprofit)), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.1, y = 0.8, paste0("Прибыль без коммиссии и без свопов"), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.7, y = 0.8, round(sum(res$faketotalprofit)), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.1, y = 0.75, paste0("Количество сделок по доллару"), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.7, y = 0.75, res$num, cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.1, y = 0.7, "Поза по доллару", cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.7, y = 0.7, res$posdol + res$swapres$posstart, cex = 1.3, col = acol, adj = c(0, 0))
  step <- 0.05
  valstart <- 0.7-step
#  for (i in 1:length(res$seclist)) {
#    secur <- res$seclist[i]
#    text(x = 0.1, y = valstart, paste("Поза по", secur), cex = 1.3, col = acol, adj = c(0, 0))
#    text(x = 0.7, y = valstart, res$posfuts[i], cex = 1.3, col = acol, adj = c(0, 0))
#    valstart <- valstart - step
#  }
  for (i in 1:length(res$seclist)) {
    secur <- res$seclist[i]
    if (res$trueprofsaggr[i] <= 0) {
      acol <- "red"
    } else {
      acol <- "green"
    }
    text(x = 0.1, y = valstart - step, paste("Прибыль для ", secur), cex = 1.3, col = acol, adj = c(0, 0))
    text(x = 0.7, y = valstart - step, round(res$trueprofsaggr[i]), cex = 1.3, col = acol, adj = c(0, 0))
 #   text(x = 0.1, y = valstart - 2*step, paste("Рассклассифицировано по", secur), cex = 1.3, col = acol, adj = c(0, 0))
 #   text(x = 0.7, y = valstart - 2*step, paste0(posfutsaggr[i], " лотов"), cex = 1.3, col = acol, adj = c(0, 0))
    text(x = 0.1, y = valstart - 2*step, paste("Прибыль без коммиссии для", secur), cex = 1.3, col = acol, adj = c(0, 0))
    text(x = 0.7, y = valstart - 2*step, round(sum(res$fakeprofsaggr[i])), cex = 1.3, col = acol, adj = c(0, 0))
    text(x = 0.1, y = valstart - 3*step, paste("Количество сделок по доллару для", secur), cex = 1.3, col = acol, adj = c(0, 0))
    text(x = 0.7, y = valstart - 3*step, res$numaggr[i], cex = 1.3, col = acol, adj = c(0, 0))
    valstart <- valstart - 4*step
  }
  if (sum(res$trueproffutnevyazka) <= 0) {
    acol <- "red"
  } else {
    acol <- "green"
  }
  text(x = 0.1, y = valstart - step, paste0("Прибыль от нерасклассифицированного"), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.7, y = valstart - step, round(sum(res$trueproffutnevyazka)), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.1, y = valstart - 2*step, paste0("Всего не удалось рассклассифицировать"), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.7, y = valstart - 2*step, paste(sum(res$num - res$numaggr), "сделок по доллару"), cex = 1.3, col = acol, adj = c(0, 0))  
}
AnalyzeWithClassification <- function(res2, tabdol, tabfut) {
  tabfut <- as.data.table(as.data.frame(tabfut))
  tabdol <- as.data.table(as.data.frame(tabdol))
  res2 <- as.data.table(as.data.frame(res2))

  tabfut[, Security := substr(Security, 1, 4)]
  seclist <- unique(tabfut$Security)
  res2[, si.sec := substr(si.sec, 1, 4)]
  
  #total statistics dollar
  posdol <- tabdol[, sum(Volume)]
  num <- nrow(tabdol)
  numsell <- nrow(tabdol[Direction == "Sell", ])
  numbuy <- nrow(tabdol[Direction == "Buy", ])
  lastdolprice <- tabdol$Price[nrow(tabdol)]
  fakeprofdol <- tabdol[, sum(-1000*Price*Volume)]  + 1000*posdol*lastdolprice
  trueprofdol <- fakeprofdol - tabdol[, sum(Commission)]   

print("dollar")
print(posdol)
print(lastdolprice)
print(c(fakeprofdol, trueprofdol))


  posfuts <- c()
  lastfutprices <- c()
  fakeproffuts <- c()
  trueproffuts <- c()
  posfutsaggr <- c()
  posdolsaggr <- c()
  fakeproffutsaggr <- c()
  trueproffutsaggr <- c()
  fakeprofdolsaggr <- c()
  trueprofdolsaggr <- c()
  numaggr <- c()
  for (secur in seclist) {
    #total statistics for secur-futures
    tabfutred <- tabfut[Security == secur, ]
    posfut <- tabfutred[, sum(Volume)]
    posfuts <- c(posfuts, posfut)
    lastfutprice <- tabfutred$Price[nrow(tabfutred)]
    lastfutprices <- c(lastfutprices, lastfutprice)
    fakeproffut <- tabfutred[, sum(-Price*Volume)] + posfut*lastfutprice
    fakeproffuts <- c(fakeproffuts, fakeproffut)
    trueproffuts <- c(trueproffuts, fakeproffut - tabfutred[, sum(Commission)])
    
    #aggregated statistics for secur-futures (taken from res2)
    resred <- res2[si.sec == secur, ]
    posfutaggr <- resred[, sum(si.vol)]
    posfutsaggr <- c(posfutsaggr, posfutaggr)
    posdolaggr <- resred[, sum(usd.vol)]
    posdolsaggr <- c(posdolsaggr, posdolaggr)
    fakeproffutaggr <- resred[, sum(-si.price*si.vol)] + posfutaggr*lastfutprice
    trueproffutaggr <- fakeproffutaggr - resred[, sum(si.commis)] 
    fakeproffutsaggr <- c(fakeproffutsaggr, fakeproffutaggr)
    trueproffutsaggr <- c(trueproffutsaggr, trueproffutaggr)
    fakeprofdolaggr <- resred[, sum(-1000*usd.price*usd.vol)] + 1000*posdolaggr*lastdolprice
    trueprofdolaggr<- fakeprofdolaggr - resred[, sum(usd.commis)] 
    fakeprofdolsaggr <- c(fakeprofdolsaggr, fakeprofdolaggr)
    trueprofdolsaggr <- c(trueprofdolsaggr, trueprofdolaggr)
    numaggr <- c(numaggr, nrow(resred))
  }

print("futures")
print(posfuts)
print(lastfutprices)
print(fakeproffuts)
print(trueproffuts)
print("aggregated")
print(posfutsaggr)
print(posdolsaggr)
print(fakeproffutsaggr)
print(trueproffutsaggr)
print(fakeprofdolsaggr)
print(trueprofdolsaggr)
  
  #nevyazka statistics
  posdolnevyazka <- posdol - sum(posdolsaggr)
  fakeprofdolnevyazka <- fakeprofdol - sum(fakeprofdolsaggr)
  trueprofdolnevyazka <- trueprofdol - sum(trueprofdolsaggr)
  posfutnevyazka <- posfuts - posfutsaggr 
  fakeproffutnevyazka <- fakeproffuts - fakeproffutsaggr
  trueproffutnevyazka <- trueproffuts - trueproffutsaggr

print("nevyazka")
print(posdolnevyazka)
print(fakeprofdolnevyazka)
print(trueprofdolnevyazka)
print(posfutnevyazka)
print(fakeproffutnevyazka)
print(trueproffutnevyazka)

list(seclist = seclist,
     numaggr = numaggr, 
     num = num, numsell = numsell, numbuy = numbuy, lastdolprice = lastdolprice, lastfutprices = lastfutprices,
     faketotalprofit = c(fakeprofdol, fakeproffuts), truetotalprofit = c(trueprofdol, trueproffuts), posdol = posdol,
     posfuts = posfuts, posdolsaggr = posdolsaggr,
     posfutsaggr = posfutsaggr, fakeprofsaggr = fakeproffutsaggr + fakeprofdolsaggr, trueprofsaggr = trueproffutsaggr + trueprofdolsaggr,
     posdolnevyazka = posdolnevyazka, posfutnevyazka = posfutnevyazka,
     fakeproffutnevyazka = fakeprofdolnevyazka + fakeproffutnevyazka,
     trueproffutnevyazka = trueprofdolnevyazka + trueproffutnevyazka
    )
}
AnalyzeTodTomDeals <- function(swaptab, adate) {
  swaptab <- as.data.table(as.data.frame(swaptab))
  swaptab[, Date := as.Date(Time)]
  swaptabred <- swaptab[Date == adate, ]
  #here fut is tom, dol is tod
  posstart <- swaptabred[, sum(si.vol)]
  swapprofit <- swaptab[, sum(-1000*(si.vol*si.price+usd.vol*usd.price) - si.commis - usd.commis)]
list(posstart = posstart, swapprofit = swapprofit)
}
AnalysisWarDealsStocks <- function(deals1, deals2, datestart, dateend, pos, noclose) {
  deals1 <- as.data.table(as.data.frame(deals1))
  deals2 <- as.data.table(as.data.frame(deals2))
  setkey(deals1, "Time")
  setkey(deals2, "Time")

  dealmaxtime <- max(c(deals1$Time, deals2$Time))
  pos1 <- deals1[, sum(Volume)] 
  pos2 <- deals2[, sum(Volume)] 

  num <- nrow(deals1)
  numsell <- nrow(deals1[Direction == "Sell", ])
  numbuy <- nrow(deals1[Direction == "Buy", ]) 

if (!noclose) {
  if (pos1 != 0) {
    res <- ClosePosWar(deals1, pos1)
    deals1 <- res$deals
    price1 <- res$price
  } 
  if (pos2 != 0) {
    res <- ClosePosWar(deals2, pos2)
    deals2 <- res$deals
    price2 <- res$price
  }
}
  deals1[Direction == "Sell" & Volume > 0, Volume := - Volume]
  deals2[Direction == "Sell" & Volume > 0, Volume := - Volume]
  prof1 <- deals1[, sum(-Volume*Price)]
  prof2 <- deals2[, sum(-Volume*Price)]
print("***")
print(pos)
print(c(pos1, pos2*10))
print(c(prof1, prof2))
list(pos = c(pos1+pos, pos2-pos/10), posprev = c(pos1, pos2), commis = sum(deals1$Commission) + sum(deals2$Commission),
     profs = prof1 + prof2, num = num, numsell = numsell, numbuy = numbuy, maxtime = dealmaxtime)
}
AnalysisWarDeals <- function(deals1, deals2, datestart, dateend, mode, stavka, pos, noclose = FALSE) {
  deals1 <- as.data.table(as.data.frame(deals1))
  deals2 <- as.data.table(as.data.frame(deals2))
  setkey(deals1, "Time")
  setkey(deals2, "Time")
 
  mod <- 1000
  deals2[, Price := Price/mod]

   #vol1 <- deals1[, sum(abs(Volume))]
  #vol2 <- deals2[, sum(abs(Volume))]
  pos1 <- deals1[, sum(Volume)]
  pos2 <- deals2[, sum(Volume)]  
  
  dealmaxtime <- max(c(deals1$Time, deals2$Time))
  num <- nrow(deals1)
  numsell <- nrow(deals1[Direction == "Sell", ])
  numbuy <- nrow(deals1[Direction == "Buy", ]) 
  avbuy <- deals1[Direction == "Buy", sum(Price*Volume)/sum(Volume)]
  avsell <- deals1[Direction == "Sell", sum(Price*Volume)/sum(Volume)]
 # commis1 <- 0.0005 
 # commis2 <- 0.00025 
 
if (noclose == FALSE) {
  if (mode == 1) {
    price1 <- NA
    price2 <- NA
    if (pos1 != 0) {
      res <- ClosePosWar(deals1, pos1)
      deals1 <- res$deals
      price1 <- res$price
    } 
    if (pos2 != 0) {
      res <- ClosePosWar(deals2, pos2)
      deals2 <- res$deals
      price2 <- res$price
    }
    stavka <- price2 - price1
    nevyazka <- 0
  } else {
    nevyazka <- -stavka*pos1
  }
} else {
  nevyazka <- 0
}
  deals1[Direction == "Sell" & Volume > 0, Volume := - Volume]
  prof1 <- deals1[, sum(-Volume*Price)]
  deals2[Direction == "Sell" & Volume > 0, Volume := - Volume]
  prof2 <- deals2[, sum(-Volume*Price)]

  res <- list(fakepl = 1000*(prof1 + prof2) + 1000*nevyazka, truepl = 1000*(prof1 + prof2) - sum(deals1$Commission) - sum(deals2$Commission) + 1000*nevyazka,
              numofdeals = num, finpos = c(pos1+pos, pos2-pos),
              finposprev = c(pos1, pos2), stavka = stavka, dealmaxtime = dealmaxtime, 
              numsell = numsell, numbuy = numbuy, avsell = avsell, avbuy = avbuy)
}
PlotAnalysisWithStocks <- function(res, swapstrut, bank, timelen) {
  plot(c(0, 1), c(0, 1), ann = FALSE, bty = 'n', type = "n", xaxt = "n", yaxt = "n")
  if (!is.null(res$plbyquotes)) {
    truepl <- res$profs - res$commis + swapstrut$prof + res$plbyquotes
  } else {
    truepl <- res$profs - res$commis + swapstrut$prof
  }
  if (truepl <= 0) {
    acol <- "red"
  } else {
    acol <- "green"
  }
  if (!is.null(res$plbyquotes)) {
    text(x = 0.1, y = 0.95, paste0("Прибыль по сделкам: "), cex = 1.3, col = acol, adj = c(0, 0))
  } else {
    text(x = 0.1, y = 0.95, paste0("Прибыль: "), cex = 1.3, col = acol, adj = c(0, 0))
  }
  text(x = 0.7, y = 0.95, round(truepl), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.1, y = 0.9, paste0("Прибыль без репо: "), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.7, y = 0.9, round(res$profs - res$commis + res$plbyquotes), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.1, y = 0.85, paste0("Прибыль от репо: "), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.7, y = 0.85, round(swapstrut$prof), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.1, y = 0.8, paste0("Прибыль без комиссии и репо: "), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.7, y = 0.8, round(res$profs + res$plbyquotes), cex = 1.3, col = acol, adj = c(0, 0))

  if (bank > 0) {
    text(x = 0.1, y = 0.75, paste0("Доходность"), cex = 1.3, col = acol, adj = c(0, 0))
    text(x = 0.7, y = 0.75, round(truepl*100*365/(timelen*bank)), cex = 1.3, col = acol, adj = c(0, 0))
  }
    text(x = 0.1, y = 0.7, paste0("Поза по 1-му: "), cex = 1.3, col = acol, adj = c(0, 0))
    text(x = 0.7, y = 0.7, round(res$pos[1]), cex = 1.3, col = acol, adj = c(0, 0))
    text(x = 0.1, y = 0.65, paste0("Поза по 2-му: "), cex = 1.3, col = acol, adj = c(0, 0))
    text(x = 0.7, y = 0.65, round(res$pos[2]), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.1, y = 0.6, "Сделок по 1-му инструменту", cex = 1.3, col = "blue", adj = c(0, 0))
  text(x = 0.7, y = 0.6, round(res$num), cex = 1.3, col = "blue", adj = c(0, 0))
  text(x = 0.1, y = 0.55, "Сделок на продажу по 1-му инструменту", cex = 1.3, col = "blue", adj = c(0, 0))
  text(x = 0.7, y = 0.55, round(res$numsell), cex = 1.3, col = "blue", adj = c(0, 0))
  text(x = 0.1, y = 0.5, "Сделок на куплю по 1-му инструменту", cex = 1.3, col = "blue", adj = c(0, 0))
  text(x = 0.7, y = 0.5, round(res$numbuy), cex = 1.3, col = "blue", adj = c(0, 0))

 if (!is.null(res$quotetime)) {
    text(x = 0.1, y = 0.4, "Поза закрыта по котировкам на", cex = 1.3, adj = c(0, 0))
    text(x = 0.7, y = 0.4, res$quotetime, cex = 1.3, adj = c(0, 0))
  } else {
    text(x = 0.1, y = 0.4, "Время последней сделки", cex = 1.3, adj = c(0, 0))
    text(x = 0.7, y = 0.4, res$maxtime, cex = 1.3, adj = c(0, 0))
  }
}
PlotAnalysisTriplet <- function(sec1, sec2, sec3, prof,
                       fullprof,
					   pos1, pos2, pos3, 
					   num1, num2, num3,
					   num4, num5,
                       mytime, noclose, bank, len, rtskef) {
  plot(c(0, 1), c(0, 1), ann = FALSE, bty = 'n', type = "n", xaxt = "n", yaxt = "n")
  if (fullprof <= 0) {
    acol <- "red"
  } else {
    acol  <- "green"
  }
  text(x = 0.1, y = 0.95, paste0("Прибыль:"), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.7, y = 0.95, round(fullprof), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.1, y = 0.9, paste0("Прибыль без комиссии:"), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.7, y = 0.9, round(prof), cex = 1.3, col = acol, adj = c(0, 0))
  if (bank>0) {
    text(x = 0.1, y = 0.85, paste0("Доходность"), cex = 1.3, col = acol, adj = c(0, 0))
	text(x = 0.7, y = 0.85, round(100*365*(fullprof/(bank*len)), 2), cex = 1.3, col = acol, adj = c(0, 0))
  }
  text(x = 0.1, y = 0.8, paste0("Поза по ", sec1), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.7, y = 0.8, pos1, cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.1, y = 0.75, paste0("Поза по ", sec2), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.7, y = 0.75, pos2, cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.1, y = 0.7, paste0("Поза по ", sec3), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.7, y = 0.7, pos3, cex = 1.3, col = acol, adj = c(0, 0))
					   					   
  text(x = 0.1, y = 0.6, paste0("Сделок по ", sec1), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.7, y = 0.6, num1, cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.1, y = 0.55, paste0("Сделок по ", sec2), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.7, y = 0.55, num2, cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.1, y = 0.5, paste0("Сделок по ", sec3), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.7, y = 0.5, num3, cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.1, y = 0.45, paste0("Сделок на продажу по ", sec1), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.7, y = 0.45, num4, cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.1, y = 0.4, paste0("Сделок на покупку по ", sec1), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.7, y = 0.4, num5, cex = 1.3, col = acol, adj = c(0, 0))
  
  text(x = 0.1, y = 0.3, paste0("StepPrice/PriceStep для ", sec2), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.7, y = 0.3, rtskef, cex = 1.3, col = acol, adj = c(0, 0))
  if (noclose) {
    text(x = 0.1, y = 0.25, paste0("Поза закрыта по котировкам на"), cex = 1.3, col = acol, adj = c(0, 0))
  } else {
    text(x = 0.1, y = 0.25, paste0("Поза закрыта по последней сделке на"), cex = 1.3, col = acol, adj = c(0, 0))  
  }
  text(x = 0.7, y = 0.25, mytime, cex = 1.3, col = acol, adj = c(0, 0))
}
 
PlotAnalysisMMVB <- function(sec1, sec2, pos1, pos2, prof1, prof2, pureprof1, pureprof2, num1, num2, num3, num4, timequotes) {
  plot(c(0, 1), c(0, 1), ann = FALSE, bty = 'n', type = "n", xaxt = "n", yaxt = "n")
  if (pureprof1 + pureprof2 <= 0) {
    acol <- "red"
  } else {
    acol  <- "green"
  }
  text(x = 0.1, y = 0.95, paste0("Прибыль:"), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.7, y = 0.95, round(pureprof1 + pureprof2), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.1, y = 0.9, paste0("Прибыль без комиссии:"), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.7, y = 0.9, round(prof1 + prof2), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.1, y = 0.85, paste0("Прибыль по ", sec1), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.7, y = 0.85, round(prof1), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.1, y = 0.8, paste0("Прибыль по ", sec2), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.7, y = 0.8, round(prof2), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.1, y = 0.75, paste0("Поза по ", sec1), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.7, y = 0.75, pos1, cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.1, y = 0.7, paste0("Поза по ", sec2), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.7, y = 0.7, pos2, cex = 1.3, col = acol, adj = c(0, 0))
  
  text(x = 0.1, y = 0.6, paste0("Сделок на продажу по ", sec1), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.7, y = 0.6, num1, cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.1, y = 0.55, paste0("Сделок на покупку по ", sec2), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.7, y = 0.55, num2, cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.1, y = 0.5, paste0("Сделок на продажу по ", sec1), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.7, y = 0.5, num3, cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.1, y = 0.45, paste0("Сделок на покупку по ", sec2), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.7, y = 0.45, num4, cex = 1.3, col = acol, adj = c(0, 0))
  
  text(x = 0.1, y = 0.35, paste0("Поза закрыта по котировкам на"), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.7, y = 0.35, timequotes, cex = 1.3, col = acol, adj = c(0, 0))

}
PlotAnalysisWithSwaps <- function(res, swapprofit, bank = 0, timelen = 0, posstart = 0, numofcreditdays, creditstavka) {
  swapprofit <- 0

  plot(c(0, 1), c(0, 1), ann = FALSE, bty = 'n', type = "n", xaxt = "n", yaxt = "n")
  if (!is.null(res$plbyquotes)) {
    truepl0 <- res$truepl + res$plbyquotes  
  } else {
    truepl0 <- res$truepl
  }
  if (truepl0 + swapprofit <= 0) {
    acol <- "red"
  } else {
    acol <- "green"
  }
   if (!is.null(res$plbyquotes)) {
    text(x = 0.1, y = 0.95, paste0("Прибыль: "), cex = 1.3, col = acol, adj = c(0, 0))
    text(x = 0.7, y = 0.95, round(truepl0 + swapprofit), cex = 1.3, col = acol, adj = c(0, 0))
   } else {
    text(x = 0.1, y = 0.95, paste0("Прибыль по сделкам: "), cex = 1.3, col = acol, adj = c(0, 0))
    text(x = 0.7, y = 0.95, round(res$truepl + swapprofit), cex = 1.3, col = acol, adj = c(0, 0))
   }
    text(x = 0.1, y = 0.9, paste0("Прибыль без комиссии: "), cex = 1.3, col = acol, adj = c(0, 0))
    text(x = 0.7, y = 0.9, round(truepl0 - (res$truepl - res$fakepl) + swapprofit), cex = 1.3, col = acol, adj = c(0, 0))
    text(x = 0.1, y = 0.85, paste0("Оценка позы на начало дня"), cex = 1.3, col = acol, adj = c(0, 0))
    text(x = 0.7, y = 0.85, round(posstart), cex = 1.3, col = acol, adj = c(0, 0))
    #text(x = 0.1, y = 0.8, paste0("Прибыль от обычных сделок"), cex = 1.3, col = acol, adj = c(0, 0))
    #text(x = 0.7, y = 0.8, round(truepl0), cex = 1.3, col = acol, adj = c(0, 0))
    text(x = 0.1, y = 0.75, paste0("Поза по 1-му: "), cex = 1.3, col = acol, adj = c(0, 0))
    text(x = 0.7, y = 0.75, round(res$finpos[1]), cex = 1.3, col = acol, adj = c(0, 0))
    text(x = 0.1, y = 0.7, paste0("Поза по 2-му: "), cex = 1.3, col = acol, adj = c(0, 0))
    text(x = 0.7, y = 0.7, round(res$finpos[2]), cex = 1.3, col = acol, adj = c(0, 0))
  text(x = 0.1, y = 0.6, "Сделок по 1-му инструменту", cex = 1.3, col = "blue", adj = c(0, 0))
  text(x = 0.7, y = 0.6, round(res$numofdeals), cex = 1.3, col = "blue", adj = c(0, 0))
  text(x = 0.1, y = 0.55, "Сделок на продажу по 1-му инструменту", cex = 1.3, col = "blue", adj = c(0, 0))
  text(x = 0.7, y = 0.55, round(res$numsell), cex = 1.3, col = "blue", adj = c(0, 0))
  text(x = 0.1, y = 0.5, "Сделок на куплю по 1-му инструменту", cex = 1.3, col = "blue", adj = c(0, 0))
  text(x = 0.7, y = 0.5, round(res$numbuy), cex = 1.3, col = "blue", adj = c(0, 0))
  text(x = 0.1, y = 0.45, "Средняя продажа", cex = 1.3, col = "blue", adj = c(0, 0))
  text(x = 0.7, y = 0.45, round(res$avsell, 5), cex = 1.3, col = "blue", adj = c(0, 0))
  text(x = 0.1, y = 0.4, "Средняя купля", cex = 1.3, col = "blue", adj = c(0, 0))
  text(x = 0.7, y = 0.4, round(res$avbuy, 5), cex = 1.3, col = "blue", adj = c(0, 0))
  if (!is.null(res$quotetime)) {
    text(x = 0.1, y = 0.3, "Поза закрыта по котировкам на", cex = 1.3, adj = c(0, 0))
    text(x = 0.7, y = 0.3, res$quotetime, cex = 1.3, adj = c(0, 0))
  } else {
    text(x = 0.1, y = 0.3, "Время последней сделки", cex = 1.3, adj = c(0, 0))
    text(x = 0.7, y = 0.3, res$dealmaxtime, cex = 1.3, adj = c(0, 0))
  }

  if (bank > 0) {
    text(x = 0.1, y = 0.2, "Доходность в процентах", cex = 1.3, adj = c(0, 0), col = acol)
    text(x = 0.7, y = 0.2, round((365*100/bank)*(truepl0 + swapprofit)/(as.numeric(timelen)), 2), cex = 1.3, adj = c(0, 0), col = acol)
	if (!is.na(numofcreditdays)) {
	  text(x = 0.1, y = 0.15, "Доходность минус кредит на наш капитал", cex = 1.3, adj = c(0, 0), col = acol)
	  text(x = 0.7, y = 0.15, round((truepl0 + swapprofit - 0.75*bank*(creditstavka/100)*(numofcreditdays/365))*(365*100/(0.25*bank*as.numeric(timelen))), 2), cex = 1.3, adj = c(0, 0), col = acol)
	}
  }

  if (res$finpos[2] < 0) {
    text(x = 0.5, y = 0.1, paste0("Поза закрыта куплей ставки по ", res$stavka), cex = 1.3, adj = c(0, 0))
  } else if (res$finpos[2] > 0) {
    text(x = 0.5, y = 0.1, paste0("Поза закрыта продажей ставки по ", res$stavka), cex = 1.3, adj = c(0, 0))
  }

}
PlotAnalysis <- function(res) {
  plot(c(0, 1), c(0, 1), ann = FALSE, bty = 'n', type = "n", xaxt = "n", yaxt = "n")
  if (res$truepl <= 0) {
    text(x = 0.1, y = 0.95, paste0("Прибыль: "), cex = 1.3, col = "red", adj = c(0, 0))
    text(x = 0.7, y = 0.95, round(res$truepl), cex = 1.3, col = "red", adj = c(0, 0))
    text(x = 0.1, y = 0.9, paste0("Прибыль без комиссии: "), cex = 1.3, col = "red", adj = c(0, 0))
    text(x = 0.7, y = 0.9, round(res$fakepl), cex = 1.3, col = "red", adj = c(0, 0))
    text(x = 0.1, y = 0.85, paste0("Поза по 1-му: "), cex = 1.3, col = "red", adj = c(0, 0))
    text(x = 0.7, y = 0.85, round(res$finpos[1]), cex = 1.3, col = "red", adj = c(0, 0))
    text(x = 0.1, y = 0.8, paste0("Поза по 2-му: "), cex = 1.3, col = "red", adj = c(0, 0))
    text(x = 0.7, y = 0.8, round(res$finpos[2]), cex = 1.3, col = "red", adj = c(0, 0))
  } else {
    text(x = 0.1, y = 0.95, paste0("Прибыль: "), cex = 1.3, col = "green", adj = c(0, 0))
    text(x = 0.7, y = 0.95, round(res$truepl), cex = 1.3, col = "green", adj = c(0, 0))
    text(x = 0.1, y = 0.9, paste0("Прибыль без комиссии: "), cex = 1.3, col = "green", adj = c(0, 0))
    text(x = 0.7, y = 0.9, round(res$fakepl), cex = 1.3, col = "green", adj = c(0, 0))
    text(x = 0.1, y = 0.85, paste0("Поза по 1-му: "), cex = 1.3, col = "green", adj = c(0, 0))
    text(x = 0.7, y = 0.85, round(res$finpos[1]), cex = 1.3, col = "green", adj = c(0, 0))
    text(x = 0.1, y = 0.8, paste0("Поза по 2-му: "), cex = 1.3, col = "green", adj = c(0, 0))
    text(x = 0.7, y = 0.8, round(res$finpos[2]), cex = 1.3, col = "green", adj = c(0, 0))
  }
  text(x = 0.1, y = 0.7, "Сделок по 1-му инструменту", cex = 1.3, col = "blue", adj = c(0, 0))
  text(x = 0.7, y = 0.7, round(res$numofdeals), cex = 1.3, col = "blue", adj = c(0, 0))
  text(x = 0.1, y = 0.65, "Сделок на продажу по 1-му инструменту", cex = 1.3, col = "blue", adj = c(0, 0))
  text(x = 0.7, y = 0.65, round(res$numsell), cex = 1.3, col = "blue", adj = c(0, 0))
  text(x = 0.1, y = 0.6, "Сделок на куплю по 1-му инструменту", cex = 1.3, col = "blue", adj = c(0, 0))
  text(x = 0.7, y = 0.6, round(res$numbuy), cex = 1.3, col = "blue", adj = c(0, 0))
  text(x = 0.1, y = 0.55, "Средняя продажа", cex = 1.3, col = "blue", adj = c(0, 0))
  text(x = 0.7, y = 0.55, round(res$avsell, 5), cex = 1.3, col = "blue", adj = c(0, 0))
  text(x = 0.1, y = 0.5, "Средняя купля", cex = 1.3, col = "blue", adj = c(0, 0))
  text(x = 0.7, y = 0.5, round(res$avbuy, 5), cex = 1.3, col = "blue", adj = c(0, 0))
  text(x = 0.1, y = 0.4, "Время последней сделки", cex = 1.3, adj = c(0, 0))
  text(x = 0.7, y = 0.4, res$dealmaxtime, cex = 1.3, adj = c(0, 0))
  
  if (res$finpos[2] < 0) {
    text(x = 0.5, y = 0.2, paste0("Поза закрыта куплей ставки по ", res$stavka), cex = 1.3, adj = c(0, 0))
  } else if (res$finpos[2] > 0) {
    text(x = 0.5, y = 0.2, paste0("Поза закрыта продажей ставки по ", res$stavka), cex = 1.3, adj = c(0, 0))
  }
}
ClosePosWar <- function(deals, finpos) {
 # vec <- deals$Direction
 # if (finpos < 0) {
 #   tempvals <- deals$id[vec == "Buy"]
  #} else if (finpos > 0) {
 #   tempvals <- deals$id[vec == "Sell"]
 # } else {tempvals <- NA}
 # if (length(tempvals) == 0) {
 #  tempvals <- deals$id[nrow(deals)]
 # }
   lastid <- nrow(deals)
#  lastid <- tempvals[length(tempvals)]
  laststr <- deals[lastid, ]
  if (finpos > 0) {
    laststr$Direction <- "Sell"
  } else {
    laststr$Direction <- "Buy"
  }
  laststr$Commission <- abs(laststr$Commission/laststr$Volume)
  
  	print("the str")
	print(laststr)

#print(finpos)
#print(laststr)
 # for (j in 1:abs(finpos)) {
 #   deals <- rbind(deals, laststr)
 # }
  deals <- rbind(deals, laststr[rep(1, abs(finpos)),])
  deals[(nrow(deals) - abs(finpos) + 1):nrow(deals), Volume := 1]
  deals[(nrow(deals) - abs(finpos) + 1):nrow(deals), Volume := 1]
list(deals = deals, price = deals$Price[lastid])
}
ProcessDealsFromBaseTriplet <- function(tab, secname1, secname2, secname3, commentpattern = "") {
  tabmod <- data.frame(Time = as.POSIXct(strptime(paste(tab$Date, tab$Time), "%d.%m.%Y %H:%M:%S")), 
                    Security = paste(tab$SecurityCode, "FORTS", sep = "@"), Price = tab$Price, Volume = tab$Volume, 
                    Side = ifelse(tab$Side == "Купля", "Buy", "Sell"), Commission = tab$Commission, 
                    Comment = tab$Comment)
 
  if (nrow(tabmod) == 0) {
    return(tabmod)
  }
  tabmod$Security <- toupper(tabmod$Security)
  tabmod <- as.data.table(tabmod)
  tabmod$Direction <- tabmod$Side
  tabmod[, ":="(Volume = Volume*ifelse(Side == "Buy", 1, -1), Date = as.Date(Time))]
  tabmod$Security <- toupper(tabmod$Security)
  tabmod$Date <- as.Date(tabmod$Time)

  tab1 <- tabmod[Security == secname1, ]
  tab2 <- tabmod[Security == secname2, ]
  tab3 <- tabmod[Security == secname3, ]

  if (commentpattern != "") {    
    tab1 <- tab1[grepl(commentpattern, Comment), ]
	tab2 <- tab2[grepl(commentpattern, Comment), ]
	tab3 <- tab3[grepl(commentpattern, Comment), ]
  }
  
  setkey(tab1, "Time")
  setkey(tab2, "Time")
  setkey(tab3, "Time")
  tab1[, id := 1:nrow(tab1)]
  tab2[, id := 1:nrow(tab2)]
  tab3[, id := 1:nrow(tab3)]
  
 return(list(deals1 = tab1, deals2 = tab2, deals3 = tab3)) 
}
ProcessDealsFromBaseHistTriplet <- function(tab, secname1, secname2, secname3, commentpattern = "") {
  tabmod <- data.frame(Time = as.POSIXct(tab$Date), 
                    Security = tab$Security, Price = tab$Price, Volume = tab$Volume, 
                    Side = tab$Side, Commission = tab$Commission, Comment = tab$Comment)

  if (nrow(tabmod) == 0) {
    return(tabmod)
  }
  tabmod$Security <- toupper(tabmod$Security)
  tabmod <- as.data.table(tabmod)
  tabmod$Direction <- tabmod$Side
  tabmod[, ":="(Volume = Volume*ifelse(Side == "Buy", 1, -1), Date = as.Date(Time))] 
  tabmod$Security <- toupper(tabmod$Security)
  tabmod$Date <- as.Date(tabmod$Time)
  
  tab1 <- tabmod[Security == secname1, ]
  tab2 <- tabmod[Security == secname2, ]
  tab3 <- tabmod[Security == secname3, ]

  if (commentpattern != "") {    
    tab1 <- tab1[grepl(commentpattern, Comment), ]
	tab2 <- tab2[grepl(commentpattern, Comment), ]
	tab3 <- tab3[grepl(commentpattern, Comment), ]
  }
  
  setkey(tab1, "Time")
  setkey(tab2, "Time")
  setkey(tab3, "Time")
  tab1[, id := 1:nrow(tab1)]
  tab2[, id := 1:nrow(tab2)]
  tab3[, id := 1:nrow(tab3)]

 return(list(deals1 = tab1, deals2 = tab2, deals3 = tab3))   
}
ProcessDealsFromBaseMMVB <- function(tab, secname1, secname2, commentpattern1 = "", commentpattern2 = "", ...) {
  tabmod <- data.frame(Time = as.POSIXct(strptime(paste(tab$Date, tab$Time), "%d.%m.%Y %H:%M:%S")), 
                    Security = paste(tab$SecurityCode, "FORTS", sep = "@"), Price = tab$Price, Volume = tab$Volume, 
                    Side = ifelse(tab$Side == "Купля", "Buy", "Sell"), Commission = tab$Commission, 
                    Comment = tab$Comment)
  if (nrow(tabmod) == 0) {
    return(tabmod)
  }
  tabmod$Security <- toupper(tabmod$Security)
  tabmod <- as.data.table(tabmod)
  tabmod$Direction <- tabmod$Side
  tabmod[, ":="(Volume = Volume*ifelse(Side == "Buy", 1, -1), Date = as.Date(Time))]
  tabmod$Security <- toupper(tabmod$Security)
  tabmod$Date <- as.Date(tabmod$Time)
  
  tab1 <- tabmod[Security == secname1, ]
  tab2 <- tabmod[Security == secname2, ]
  
  if (grepl("MM", secname1)) {weight1 <- 0.5/0.05} else if (grepl("MX", secname1)) {weight1 <- 1}
  if (grepl("MM", secname2)) {weight2 <- 0.5/0.05} else if (grepl("MX", secname2)) {weight2 <- 1}

  tab1[, Price := Price*weight1]
  tab2[, Price := Price*weight2]
  
  if (commentpattern1 != "") {    
    tab1 <- tab1[grepl(commentpattern1, Comment), ]
  }
  if (commentpattern2 != "") {
    tab2 <- tab2[commentpattern2 == substr(Comment, 6, 6), ]
  }

  setkey(tab1, "Time")
  setkey(tab2, "Time")
  tab1[, id := 1:nrow(tab1)]
  tab2[, id := 1:nrow(tab2)]
  
 return(list(deals = tab1, orders = tab2)) 
}
ProcessDealsFromBaseHistoryMMVB <- function(tab, secname1, secname2, commentpattern1 = "", commentpattern2 = "", ...) {
  tabmod <- data.frame(Time = as.POSIXct(tab$Date), 
                    Security = tab$Security, Price = tab$Price, Volume = tab$Volume, 
                    Side = tab$Side, Commission = tab$Commission, Comment = tab$Comment)
  if (nrow(tabmod) == 0) {
    return(tabmod)
  }
  tabmod$Security <- toupper(tabmod$Security)
  tabmod <- as.data.table(tabmod)
  tabmod$Direction <- tabmod$Side
  tabmod[, ":="(Volume = Volume*ifelse(Side == "Buy", 1, -1), Date = as.Date(Time))] 
  tabmod$Security <- toupper(tabmod$Security)
  tabmod$Date <- as.Date(tabmod$Time)
  
  tab1 <- tabmod[Security == secname1, ]
  tab2 <- tabmod[Security == secname2, ]
  
  if (grepl("MM", secname1)) {weight1 <- 0.5/0.05} else if (grepl("MX", secname1)) {weight1 <- 1}
  if (grepl("MM", secname2)) {weight2 <- 0.5/0.05} else if (grepl("MX", secname2)) {weight2 <- 1}

  tab1[, Price := Price*weight1]
  tab2[, Price := Price*weight2]
  
  if (commentpattern1 != "") {    
    tab1 <- tab1[grepl(commentpattern1, Comment), ]
  }
  if (commentpattern2 != "") {
    tab2 <- tab2[commentpattern2 == substr(Comment, 6, 6), ]
  }
  setkey(tab1, "Time")
  setkey(tab2, "Time")
  tab1[, id := 1:nrow(tab1)]
  tab2[, id := 1:nrow(tab2)]
  
  return(list(deals = tab1, orders = tab2))
} 
GetDealsForMainTriplet <- function(portfolio, datestart, dateend, secname1, secname2, secname3, timestart = "00:00:00", timeend = "23:59:59", commentpattern = "") {
  dealsnew <- GetDealsFromBase(portfolio, portfolio, datestart, dateend)
  dealshist <- GetDealsFromBaseHistory(portfolio, portfolio, datestart, dateend)

  if (nrow(dealsnew)>0) {
    datnew <- ProcessDealsFromBaseTriplet(dealsnew, secname1, secname2, secname3, commentpattern = commentpattern)
  }  
  if (nrow(dealshist)>0) {
    dathist <- ProcessDealsFromBaseHistTriplet(dealshist, secname1, secname2, secname3, commentpattern = commentpattern)
  }
  if (nrow(dealsnew) == 0 & nrow(dealshist) == 0) {stop("No deals in this time period!")}
  if (nrow(dealshist)>0 & nrow(dealsnew)==0) {
    print("hist")
    dat <- dathist
  } else if (nrow(dealsnew)>0 & nrow(dealshist)==0) {
    print("new")
    dat <- datnew
  } else {
  print("else")
    datnew$deals1 <- datnew$deals1[!(datnew$deals1$Date %in% unique(dathist$deals1$Date)), ] 
	datnew$deals2 <- datnew$deals2[!(datnew$deals2$Date %in% unique(dathist$deals2$Date)), ] 
    datnew$deals3 <- datnew$deals3[!(datnew$deals3$Date %in% unique(dathist$deals3$Date)), ] 

    dat <- (list(deals1 = rbind(dathist$deals1, datnew$deals1),
	            deals2 = rbind(dathist$deals2, datnew$deals2),
				deals3 = rbind(dathist$deals3, datnew$deals3)))
  }
  
  dat$deals1 <- dat$deals1[Time >= as.POSIXct(paste(as.character(datestart), timestart)) & Time <= as.POSIXct(paste(as.character(dateend), timeend)), ]
  dat$deals2 <- dat$deals2[Time >= as.POSIXct(paste(as.character(datestart), timestart)) & Time <= as.POSIXct(paste(as.character(dateend), timeend)), ]
  dat$deals3 <- dat$deals3[Time >= as.POSIXct(paste(as.character(datestart), timestart)) & Time <= as.POSIXct(paste(as.character(dateend), timeend)), ]  
  print("ended")
dat
}
GetDealsForMain <- function(portfolio1, portfolio2, datestart, dateend, secname1, secname2, weights = NA, eps = NA, filtered = TRUE,
                            commentpattern1 = "", commentpattern2 = "", timestart = "00:00:00", timeend = "23:59:59") {
  dealsnew <- GetDealsFromBase(portfolio1, portfolio2, datestart, dateend)
  dealshist <- GetDealsFromBaseHistory(portfolio1, portfolio2, datestart, dateend)
  
  baddate <- as.Date("2017-08-03")
    
  if ((datestart <= baddate) & (baddate <= dateend) & (portfolio2 == 'R0L0LL4') & (portfolio1 == 'M20569200009')) {
    dealswar <- fread("C:\\Saule\\wardeals.txt", sep = ';', select = c("TradeTime", "Security", "Price", "Volume", "Direction", "Comment"), dec = ',')
  
    comusd <- 0.91
    comsi <- 0.8
  
    dealswar[!(Security %in% c("USD000UTSTOM@CETS", "SIU7@FORTS")), Commission := 0]
    dealswar[Security == "USD000UTSTOM@CETS", Commission := Volume*comusd]
    dealswar[Security == "SIU7@FORTS", Commission := Volume*comsi]
    dealswar[, TradeTime := as.POSIXct(TradeTime, format = "%d-%m-%Y %H:%M:%S.%OS")]
	dealswar <- data.table(Date = dealswar$TradeTime, Security = dealswar$Security, Price = dealswar$Price, Volume = dealswar$Volume, Side = dealswar$Direction, Commission = dealswar$Commission, Comment = dealswar$Comment)
	dealswar <- dealswar[as.Date(Date) == baddate, ]
	dealswar <- as.data.frame(dealswar)
	
	dealsnew <- dealsnew[as.Date(dealsnew$Date, format = "%d.%m.%Y") != baddate, ]
	dealshist <- dealshist[as.Date(dealshist$Date) != baddate, ]
	dealshist <- rbind(dealshist, dealswar)
	dealshist <- dealshist[order(dealshist$Date), ]
  }
  print(timestart)
  print(timeend)
  
  if (grepl("MX", secname1) | grepl("MM", secname1)) {
    fun1 <- "ProcessDealsFromBaseMMVB"
	fun2 <- "ProcessDealsFromBaseHistoryMMVB"
  } else {
    fun1 <- "ProcessDealsFromBase"
	fun2 <- "ProcessDealsFromBaseHistory"
  }
  if (nrow(dealsnew) > 0) {
    datnew <- get(fun1)(dealsnew, secname1, secname2, weights, eps, filtered = filtered, 
                                   commentpattern1 = commentpattern1, commentpattern2 = commentpattern2)
	print(str(datnew))
  }
  if (nrow(dealshist) > 0) {
    dathist <- get(fun2)(dealshist, secname1, secname2, weights, eps, filtered = filtered, 
                                           commentpattern1 = commentpattern1, commentpattern2 = commentpattern2)
  }
print("finished")
ordersnew <- data.frame()
ordershist <- data.frame()

  if (nrow(dealsnew) > 0 & nrow(dealshist) > 0) {
    dealshist <- dathist$deals
    dealsnew <- datnew$deals
	print(dealsnew)
	print(tail(dealshist))
	dealshist <- dealshist[dealshist$Date != Sys.Date(), ]
    dealsnew <- dealsnew[!(dealsnew$Date %in% unique(dealshist$Date)), ] 
	print(dealsnew)
    ordershist <- dathist$orders
    ordersnew <- datnew$orders
#print(str(datnew$orders))

    ordershist <- ordershist[ordershist$Date != Sys.Date(), ]
    ordersnew <- ordersnew[!(ordersnew$Date %in% unique(ordershist$Date)), ] 
    if (length(dathist) == 3) {
      swapsnew <- datnew$swaps
      swapshist <- dathist$swaps
    }
  }
  if (nrow(dealsnew) == 0 & nrow(dealshist) == 0) {
    stop("Нет сделок за этот период")
  } else  if (nrow(dealsnew) == 0 & nrow(ordersnew) == 0){
  print("hist")
   # dat <- dathist
   tabdeals <- dathist$deals
   taborders <- dathist$orders   
   datnew <- NA
  } else if (nrow(dealshist) == 0 & nrow(ordershist) == 0) {
  print("new")
    #dat <- datnew
	tabdeals <- datnew$deals
	taborders <- datnew$orders
	dathist <- NA
  } else {
  print("both")
    tabdeals <- rbind(dealsnew, dealshist)
    taborders <- rbind(ordersnew, ordershist)
  }
    tabdeals <- tabdeals[Time >= as.POSIXct(paste(as.character(datestart), timestart)) & Time <= as.POSIXct(paste(as.character(dateend), timeend)), ]
    taborders <- taborders[Time >= as.POSIXct(paste(as.character(datestart), timestart)) & Time <= as.POSIXct(paste(as.character(dateend), timeend)), ]
    setkey(tabdeals, "Time")
    setkey(taborders, "Time")
    tabdeals$id <- 1:nrow(tabdeals)
    taborders$id <- 1:nrow(taborders)
		
    if ((length(dathist) == 3) | (length(datnew) == 3)) {
      tabswaps <- rbind(swapsnew, swapshist)
      setkey(tabswaps, "Time")
      dat <- list(deals = tabdeals, orders = taborders, swaps = tabswaps)
    } else {
      dat <- list(deals = tabdeals, orders = taborders)
    }
	print("leaving")
dat
}
GetOrdersAndCommisByPortHist <- function(datestart, dateend, port, commentchar) {
  ch <- odbcConnect("mydata", "reader", "123")
  constr <- "select count(1) from dbo.DBOrders (nolock) where [Date] >= '@d1' and [Date] <= '@d2'
             and [Portfolio] = '@p' and CHARINDEX('@c', Comment)>0"
  constr <- gsub("@d1", datestart, constr)
  constr <- gsub("@d2", dateend, constr)
  constr <- gsub("@p", port, constr)
  constr <- gsub("@c", commentchar, constr)
  counts <- sqlQuery(ch, constr)
  constr <- "select sum(commission) from dbo.DBTrades (nolock) where [Date] >= '@d1' and [Date] <= '@d2'
               and [Portfolio] = '@p' and CHARINDEX('@c', Comment)>0" 
  constr <- gsub("@d1", datestart, constr)
  constr <- gsub("@d2", dateend, constr)
  constr <- gsub("@p", port, constr)
  constr <- gsub("@c", commentchar, constr)
  commises <- sqlQuery(ch, constr)
  odbcClose(ch)  
  if (nrow(counts) == 0) {return(NA)}
data.frame(cnt = as.numeric(counts), cl = paste0(port, commentchar), sm = as.numeric(commises))
}
GetOrdersAndCommisByPort <- function(datestart, dateend, port, commentchar) {
  ch <- odbcConnect("mydata", "reader", "123")
  constr <- "select count(1) from dbo.DBQuikOrders114 (nolock) where 
             convert(Date, [Date], 103) >= '@d1' and convert(Date, [Date], 103) <= '@d2'
             and [Portfolio] = '@p' and CHARINDEX('@c', Comment)>0"
  constr <- gsub("@d1", datestart, constr)
  constr <- gsub("@d2", dateend, constr)
  constr <- gsub("@p", port, constr)
  constr <- gsub("@c", commentchar, constr)
  counts <- sqlQuery(ch, constr)
  constr <- "select sum(Commission) from dbo.DBQuikTrades114 (nolock) where 
             convert(Date, [Date], 103) >= '@d1' and convert(Date, [Date], 103) <= '@d2'
             and [Portfolio] = '@p' and CHARINDEX('@c', Comment)>0"
  constr <- gsub("@d1", datestart, constr)
  constr <- gsub("@d2", dateend, constr)
  constr <- gsub("@p", port, constr)
  constr <- gsub("@c", commentchar, constr)
  commises <- sqlQuery(ch, constr) 
  odbcClose(ch)  
  if (nrow(counts) == 0) {return(NA)}
data.frame(cnt = as.numeric(counts), cl = paste0(port, commentchar), sm = as.numeric(commises))
}
GetOrdersAndCommisFromBaseHist <- function(datestart, dateend) {
  ch <- odbcConnect("mydata", "reader", "123")
  constr <- "select a1.cnt as cnt, a1.cl as cl, a2.sm as sm from
              (select count(1) as cnt, [Portfolio] as cl from dbo.DBOrders (nolock)
               where [Date] >= '@d1' and [Date] <= '@d2' 
			   			   and [OrderId] not in
(select OrderId from dbo.DBOrders (nolock)
where [Date] >= '@d1' and [Date] <= '@d2' 
and (([SecurityCode] = 'USD000TODTOM') or ([SecurityCode] = 'EUR000TODTOM')))
               group by [Portfolio]
               having substring([Portfolio], 1, 1) = 'M') as a1
             inner join (select sum(Commission) as sm, [Portfolio] as cl from dbo.DBTrades (nolock)
               where [Date] >= '@d1' and [Date] <= '@d2'
			   			   and [OrderId] not in
(select OrderId from dbo.DBOrders (nolock)
where [Date] >= '@d1' and [Date] <= '@d2' 
and (([SecurityCode] = 'USD000TODTOM') or ([SecurityCode] = 'EUR000TODTOM')))
               group by [Portfolio] having substring([Portfolio], 1, 1) = 'M' ) as a2 on a1.cl = a2.cl"
  constr <- gsub("@d1", datestart, constr)
  constr <- gsub("@d2", dateend, constr)
    tab <- sqlQuery(ch, constr)  
  odbcClose(ch)  
tab
}
GetOrdersAndCommisFromBase <- function(datestart, dateend) {
  ch <- odbcConnect("mydata", "reader", "123")
  constr <- "select a1.cnt as cnt, a1.cl as cl, a2.sm as sm from
              (select count(1) as cnt, [Portfolio] as cl from dbo.DBQuikOrders114 (nolock)
               where convert(Date, [Date], 103) >= '@d1' and convert(Date, [Date], 103) <= '@d2' 
			   and ([SecurityCode] != 'USD000TODTOM') and ([SecurityCode] != 'EUR000TODTOM')
			   and [OrderId] not in
(select OrderId from dbo.DBQUikOrders114 (nolock)
where convert(Date, [Date], 103) >= '@d1' and convert(Date, [Date], 103) <= '@d2' 
and (([SecurityCode] = 'USD000TODTOM') or ([SecurityCode] = 'EUR000TODTOM')))
               group by [Portfolio]
               having substring([Portfolio], 1, 1) = 'M') as a1
             left join (select sum(Commission) as sm, [Portfolio] as cl from dbo.DBQuikTrades114 (nolock)
               where convert(Date, [Date], 103) >= '@d1' and convert(Date, [Date], 103) <= '@d2'
			   and [OrderId] not in
(select OrderId from dbo.DBQUikOrders114 (nolock)
where convert(Date, [Date], 103) >= '@d1' and convert(Date, [Date], 103) <= '@d2' 
and (([SecurityCode] = 'USD000TODTOM') or ([SecurityCode] = 'EUR000TODTOM')))
               group by [Portfolio] having substring([Portfolio], 1, 1) = 'M' ) as a2 on a1.cl = a2.cl
"
  constr <- gsub("@d1", datestart, constr)
  constr <- gsub("@d2", dateend, constr)
    tab <- sqlQuery(ch, constr)  
	print(tab)
 constr <- "select a1.cnt as cnt, a1.cl as cl, a2.sm as sm from
              (select count(1) as cnt, [Portfolio] as cl from dbo.DBQuikOrders113 (nolock)
               where convert(Date, [Date], 103) >= '@d1' and convert(Date, [Date], 103) <= '@d2' 
			   			   and [OrderId] not in
(select OrderId from dbo.DBQUikOrders113 (nolock)
where convert(Date, [Date], 103) >= '@d1' and convert(Date, [Date], 103) <= '@d2' 
and (([SecurityCode] = 'USD000TODTOM') or ([SecurityCode] = 'EUR000TODTOM')))
               group by [Portfolio]
               having substring([Portfolio], 1, 1) = 'M') as a1
             left join (select sum(Commission) as sm, [Portfolio] as cl from dbo.DBQuikTrades113 (nolock)
               where convert(Date, [Date], 103) >= '@d1' and convert(Date, [Date], 103) <= '@d2'
			   			   and [OrderId] not in
(select OrderId from dbo.DBQUikOrders113 (nolock)
where convert(Date, [Date], 103) >= '@d1' and convert(Date, [Date], 103) <= '@d2' 
and (([SecurityCode] = 'USD000TODTOM') or ([SecurityCode] = 'EUR000TODTOM')))
               group by [Portfolio] having substring([Portfolio], 1, 1) = 'M' ) as a2 on a1.cl = a2.cl"
  constr <- gsub("@d1", datestart, constr)
  constr <- gsub("@d2", dateend, constr)
    tab2 <- sqlQuery(ch, constr)  
	print(tab2)
  odbcClose(ch)  
  tab <- rbind(tab, tab2)
  tab$sm[is.na(tab$sm)] <- 0
  print(tab)
#tab
}
MainOrdersAndCommis <- function(datestart, dateend, port, commentchar) {
  if (!grepl("/", commentchar)) {
    return(ProcessOrdersAndCommisFromBase(datestart, dateend))
  } else {
    return(ProcessOrdersAndCommisByPort(datestart, dateend, port, commentchar))
  }
} 
ProcessOrdersAndCommisByPort <- function(datestart, dateend, port, commentchar) {
  tab1 <- GetOrdersAndCommisByPortHist(datestart, dateend, port, commentchar)
  tab2 <- GetOrdersAndCommisByPort(datestart, dateend, port, commentchar)
  if (is.na(tab2$sm)) {
    tab <- tab1
  } else if (is.na(tab1$sm)) {
    tab <- tab2
  } else {
    tab <- data.frame(cnt = tab1$cnt + tab2$cnt, cl = tab1$cl, sm = tab1$sm + tab2$sm)
  } 
  tab <- as.data.table(tab)
  tab[, rem := -cnt+4*sm]
  tab[, kef := cnt/sm]
names(tab) <- c("количество заявок", "счет", "сумма комиссии", "можно добрать заявок", "соотношение")
tab
}
ProcessOrdersAndCommisFromBase <- function(datestart, dateend) {
  tab1 <- GetOrdersAndCommisFromBaseHist(datestart, dateend)
  tab2 <- GetOrdersAndCommisFromBase(datestart, dateend)
  if (nrow(tab1) == 0) {
    tab <- as.data.table(tab2)
  }  else if (nrow(tab2) == 0) {
   tab <- as.data.table(tab1)
  } else {
    tab1 <- as.data.table(tab1)
    tab2 <- as.data.table(tab2)
    setkey(tab1, "cl")
    setkey(tab2, "cl")
    tab <- tab2[tab1]
    tab[!is.na(cnt), i.cnt := i.cnt + cnt]
    tab[!is.na(sm), i.sm := i.sm + sm]
    tab <- data.table(cnt = tab$i.cnt, cl = tab$cl, sm = tab$i.sm)
  }
  tab[, rem := -cnt+4*sm]
  tab[, kef := cnt/sm]
  tab <- rbind(data.frame(cnt = sum(tab$cnt), cl = "ALL", sm = sum(tab$sm), rem = sum(tab$rem), kef = sum(tab$cnt)/sum(tab$sm)), tab)
names(tab) <- c("количество заявок", "счет", "сумма комиссии", "можно добрать заявок", "соотношение")
tab
}
###taken from Helios
GetDealsFromBase <- function(portfolio1, portfolio2, datestart, dateend) {
  ch <- odbcConnect("mydata", "reader", "123")
  #constr <-  paste("select [Date], [Time], [SecurityCode], Price, Volume, Side from dbo.DBQuikTrades114 (nolock) where Portfolio =", portfolio1,
  #                 "or Portfolio =", portfolio2, "order by [Time]")
#  constr <- gsub("@d1", datestart, constr)
#  constr <- gsub("@d2", dateend, constr)
#  constr <- gsub("@p1", portfolio1,  constr)
#  constr <- gsub("@p2", portfolio2,  constr)
#print(constr)
#  tab0 <- sqlQuery(ch, constr)
  
  constr <- "select [Date], [Time], [SecurityCode], Price, Volume, Side, Commission, Comment, [ClassCode] from dbo.DBQuikTrades113 (nolock) where (Portfolio = '@p1'  or Portfolio = '@p2') 
            and (convert(Date, [Date], 103) >= '@d1') and  (convert(Date, [Date], 103) <= '@d2')"
    constr <- gsub("@d1", datestart, constr)
    constr <- gsub("@d2", dateend, constr)
    constr <- gsub("@p1", portfolio1,  constr)
    constr <- gsub("@p2", portfolio2,  constr)
    print(constr)
    tab <- sqlQuery(ch, constr)  
if (nrow(tab) == 0) {
    constr2 <- "select [Date], [Time], [SecurityCode], Price, Volume, Side, Commission, Comment, [ClassCode] from dbo.DBQuikTrades114 (nolock) where (Portfolio = '@p1'  or Portfolio = '@p2') 
            and (convert(Date, [Date], 103) >= '@d1') and  (convert(Date, [Date], 103) <= '@d2')"
    constr2 <- gsub("@d1", datestart, constr2)
    constr2 <- gsub("@d2", dateend, constr2)
    constr2 <- gsub("@p1", portfolio1,  constr2)
    constr2 <- gsub("@p2", portfolio2,  constr2)
    print(constr2)
    tab2 <- sqlQuery(ch, constr2)  

  odbcClose(ch)
  return(rbind(tab, tab2))
} else {
  return(tab)
}
}
GetDealsFromBaseHistory <- function(portfolio1, portfolio2, datestart, dateend) {
  ch <- odbcConnect("mydata", "reader", "123")
  constr <- "select [Date], [Security], Price, Volume, Side, Commission, Comment from dbo.DBTrades (nolock) where (Portfolio = '@p1'  or Portfolio = '@p2') 
                       and ([Date] >= '@d1') and  ([Date] <= '@d2 23:59:59')"

  constr <- gsub("@d1", datestart, constr)
    constr <- gsub("@d2", dateend, constr)
    constr <- gsub("@p1", portfolio1,  constr)
    constr <- gsub("@p2", portfolio2,  constr)
    print(constr)
    tab <- sqlQuery(ch, constr)  	
  odbcClose(ch)
  if (portfolio1 == "MB0177810692" & portfolio2 == "R0L0LL5" & datestart <= as.Date("2016-09-21") & dateend >= as.Date("2016-09-21")) {
    htab <- fread("C:\\Saule\\LostTrades.csv")
	print(lapply(htab, class))
	print(lapply(tab, class))
	print(htab)
	htab$Date <- as.POSIXct(htab$Date)
    return(rbind(tab, htab))
  } else {
    return(tab)  
  }
}
GetModByInstr <- function(instrname) {
  if (instrname == "USD000UTSTOM@CETS" | instrname == "EUR_RUB__TOM@CETS") {
    return(1000)
  } else if (instrname == "SBER@TQBR" | instrname == "GAZP@TQBR" | instrname == "SBERP@TQBR" | instrname == "ROSN@TQBR") {
    return(100)
  } else if (instrname == "LKOH@TQBR" | instrname == "GMKN@TQBR") {
    return(10)
  } else if (instrname == "VTBR@TQBR") {
    return(100000)
  } else {
    return(NA)
  }
}
ProcessDealsFromBaseHistory <- function(tab, sec1, sec2, weights = NA, eps = NA, filtered = TRUE,
                                        commentpattern1 = "", commentpattern2 = "") {
print("process history")
  if (is.na(weights)) {
    weights <- c(1, 1)
  }
  tabmod <- data.frame(Time = as.POSIXct(tab$Date), 
                    Security = tab$Security, Price = tab$Price, Volume = tab$Volume, 
                    Side = tab$Side, Commission = tab$Commission, Comment = tab$Comment)
  if (nrow(tabmod) == 0) {
    return(tabmod)
  }
  tabmod$Security <- toupper(tabmod$Security)

print(unique(tabmod$Security))
print(summary(tabmod))

  tabmod <- as.data.table(tabmod)
  tabmod$Direction <- tabmod$Side
  tabmod[, ":="(Volume = Volume*ifelse(Side == "Buy", 1, -1), Date = as.Date(Time))]
  
  print(tabmod[Security == "SIZ6@FORTS", sum(Volume)])
  print(tabmod[Security %in% c("USD000UTSTOM@CETS", "USD000000TOD@CETS"), sum(Volume)])  
  
  tabmod$Security <- toupper(tabmod$Security)
  if (filtered) {
    if (sec1 == "USD000UTSTOM@CETS" | sec1 == "USD000000TOD@CETS") {
      tabmod[Security == "USD000000TOD@CETS" | Security == "USD000UTSTOM@CETS", Security := sec1]
	  tabmod <- tabmod[Security != "USD000TODTOM@CETS", ]
    } else if (sec1 == "EUR_RUB__TOM@CETS") {
      tabmod[Security == "EUR_RUB__TOD@CETS", Security := sec1]
	  tabmod <- tabmod[Security != "EUR000TODTOM@CETS"]
    }
  }
  tabmod[Security == sec1, Volume := Volume*weights[1]]
  if (filtered) {
    if (sec2 == "SI@FORTS" | sec2 == "EU@FORTS") {
      tabmod[grepl(substr(sec2, 1, 2), Security) & grepl("@FORTS", Security), Security := sec2]
    } else {
      tabmod[grepl(substr(sec2, 1, 4), Security), Security := sec2]
    }
  }
  tabmod[Security == sec2, Volume := Volume*weights[2]]
  
  if (filtered == FALSE) {
    if (sec1 == "USD000UTSTOM@CETS" | sec1 == "USD000000TOD@CETS") {
      tab1 <- tabmod[Security %in% c("USD000UTSTOM@CETS", "USD000000TOD@CETS", "USD000TODTOM@CETS"), ]
    } else if (sec1 == "EUR_RUB__TOM@CETS") {
      tab1 <- tabmod[Security %in% c("EUR_RUB__TOM@CETS", "EUR_RUB__TOD@CETS", "EUR000TODTOM@CETS")]
    }
	
    if (sec2 == "SI@FORTS" | sec2 == "EU@FORTS") {
      tab2 <- tabmod[grepl(substr(sec2, 1, 2), Security) & grepl("@FORTS", Security), ]
    } else {
      tab2 <- tabmod[grepl(substr(sec2, 1, 4), Security), ]
    }    
  } else {
      tab1zero <- tabmod[grepl(substr(sec1, 1, 5), Security), ]
      tab1swaps <- tab1zero[grepl("EQRP", Security) & Price >= 5 & Price <= 20,]
      tab1 <- tab1zero[!(grepl("EQRP", Security) & Price >= 5 & Price <= 20), ]
      tab1[, Security := sec1]
      tab2 <- tabmod[grepl(substr(sec2, 1, 2), Security), ]
      tab2[, Security := sec2]
  }

  tab1[, Volume := Volume*weights[1]]
  tab2[, Volume := Volume*weights[2]]
    
  tab1$Date <- as.Date(tab1$Time)
  tab2$Date <- as.Date(tab2$Time)

  if (commentpattern1 != "") {    
    tab1 <- tab1[grepl(commentpattern1, Comment), ]
  }
  if (commentpattern2 != "") {
    tab2 <- tab2[commentpattern2 == substr(Comment, 6, 6), ]
  }
  setkey(tab1, "Time")
  setkey(tab2, "Time")
  tab1[, id := 1:nrow(tab1)]
  tab2[, id := 1:nrow(tab2)]
  if (sec1 %in% c("USD000UTSTOM@CETS", "EUR_RUB__TOM@CETS", "USD000000TOD@CETS")) {    
    return(list(deals = tab1, orders = tab2))
  } else {
    return(list(deals = tab1, orders = tab2, swaps = tab1swaps))
  }
}
ProcessDealsFromBase <- function(tab, sec1, sec2, weights = NA, eps = NA, filtered = TRUE, commentpattern1 = "", commentpattern2 = "") {
print("process")
  if (is.na(weights)) {
    weights <- c(1, 1)
  }
  tabmod <- data.frame(Time = as.POSIXct(strptime(paste(tab$Date, tab$Time), "%d.%m.%Y %H:%M:%S")), 
                    Security = paste(tab$SecurityCode, tab$ClassCode, sep = "@"), Price = tab$Price, Volume = tab$Volume, 
                    Side = ifelse(tab$Side == "Купля", "Buy", "Sell"), Commission = tab$Commission, 
                    Comment = tab$Comment)
  if (nrow(tabmod) == 0) {
    return(tabmod)
  }
  tabmod$Security <- toupper(tabmod$Security)
  tabmod <- as.data.table(tabmod)
  tabmod$Direction <- tabmod$Side
  tabmod[, ":="(Volume = Volume*ifelse(Side == "Buy", 1, -1), Date = as.Date(Time))]
print(c(sec1, sec2))
 # sec1short <- strsplit(sec1, '@')[[1]][1]
 # sec2short <- strsplit(sec2, '@')[[1]][1]
  tabmod$Security <- toupper(tabmod$Security)
 # tabmod[Security == sec1short, Security := sec1]
  if (filtered) { 
    if (sec2 == "SI@FORTS" | sec2 == "EU@FORTS") {
      tabmod[grepl(substr(sec2, 1, 2), Security), Security := sec2]
    } else {
      tabmod[grepl(substr(sec2, 1, 4), Security), Security := sec2]
    }
  }
  if (filtered) {
    if (sec1 == "USD000UTSTOM@CETS" | sec1 == "USD000000TOD@CETS") {
      tabmod[Security == "USD000000TOD@CETS" | Security == "USD000UTSTOM@CETS", Security := sec1]
	  tabmod <- tabmod[Security != "USD000TODTOM@CETS", ]
    } else if (sec1 == "EUR_RUB__TOM@CETS") {
      tabmod[Security == "EUR_RUB__TOD@CETS", Security := sec1]
	  tabmod <- tabmod[Security != "EUR000TODTOM@CETS", ]
    }
  }
  tabmod[Security == sec1, Volume := Volume*weights[1]]
  tabmod[Security == sec2, Volume := Volume*weights[2]]
print("weights")
  if (filtered == FALSE) {
    if (sec1 == "USD000UTSTOM@CETS" | sec1 == "USD000000TOD@CETS") {
      tab1 <- tabmod[Security %in% c("USD000UTSTOM@CETS", "USD000000TOD@CETS", "USD000TODTOM@CETS"), ]
    } else if (sec1 == "EUR_RUB__TOM@CETS") {
      tab1 <- tabmod[Security %in% c("EUR_RUB__TOM@CETS", "EUR_RUB__TOD@CETS", "EUR000TODTOM@CETS")]
    }
    if (sec2 == "SI@FORTS" | sec2 == "EU@FORTS") {
      tab2 <- tabmod[grepl(substr(sec2, 1, 2), Security), ]
    } else {
      tab2 <- tabmod[grepl(substr(sec2, 1, 4), Security), ]
    }    
  } else {
    tab1zero <- tabmod[grepl(substr(sec1, 1, 5), Security), ]
    tab1swaps <- tab1zero[grepl("EQRP", Security) & Price >= 5 & Price <= 20,]
    tab1 <- tab1zero[!(grepl("EQRP", Security) & Price >= 5 & Price <= 20), ]
    tab1[, Security := sec1]
    tab2 <- tabmod[grepl(substr(sec2, 1, 2), Security), ]
    tab2[, Security := sec2]
  }
  tab1[, Volume := Volume*weights[1]]
  tab2[, Volume := Volume*weights[2]]
  tab1$Date <- as.Date(tab1$Time)
  tab2$Date <- as.Date(tab2$Time)

  if (commentpattern1 != "") {    
    tab1 <- tab1[grepl(commentpattern1, Comment), ]
  }
  if (commentpattern2 != "") {
    tab2 <- tab2[commentpattern2 == substr(Comment, 6, 6), ]
  }

  setkey(tab1, "Time")
  setkey(tab2, "Time")
  tab1[, id := 1:nrow(tab1)]
  tab2[, id := 1:nrow(tab2)]
  if (sec1 %in% c("USD000UTSTOM@CETS", "EUR_RUB__TOM@CETS", "USD000000TOD@CETS")) {    
    return(list(deals = tab1, orders = tab2))
  } else {
    return(list(deals = tab1, orders = tab2, swaps = tab1swaps))
  }
}
