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
GetTabsForNinthPair <- function(adate, port1 = NA, port2 = NA) {
 # if (adate <= as.Date("2016-10-17")) {
 #   dat <- GetBrandNewDeals("MB0177810926", "R0L0LL9", adate, adate, "USD000UTSTOM@CETS", "SIZ6@FORTS", "", "", "00:00:00", "23:59:59")
 # } else {
 #   dat <- GetBrandNewDeals("M20569200011", "R0L0LL9", adate, adate, "USD000UTSTOM@CETS", "SIZ6@FORTS", "", "", "00:00:00", "23:59:59") 
 # }
  dat <- GetBrandNewDeals(port1, port2, adate, adate, "USD000UTSTOM@CETS", "SIZ6@FORTS", "", "", "00:00:00", "23:59:59")
  tabtod <- dat$tod
  tabtom <- dat$tom
  tabfut <- dat$fut
  gtabtod <- EnlargeTab(tabtod)
  gtabtom <- EnlargeTab(tabtom)
  gtabfut <- EnlargeTab(tabfut)
  hdat <- MatchTabs(gtabtod, gtabtom)
  gtabdol <- hdat$secondnotmatched
  hdat2 <- MatchTabs(gtabdol, gtabfut)
#list(hdat = hdat, hdat2 = hdat2)
list(swaps = hdat$matched, deals = hdat2$matched, rel = nrow(hdat2$firstnotmatched) + nrow(hdat2$secondnotmatched))
}
DiminishDeals <- function(tab) {
  tab[, list(Time = head(Time, 1), Direction = head(Direction, 1), Price = mean(Price), Security = head(Security, 1),
             Volume = length(Time), TimeNum = head(TimeNum, 1), 
			 Price2 = mean(i.Price)), by = list(TimeNum)]
}
EnlargeTab <- function(tab) {
  tab <- as.data.table(as.data.frame(tab))
  len <- tab[, sum(abs(Volume))]
  largetab <- data.frame(Time = as.POSIXct(rep(NA, len)),
                         Direction = rep("NA", len),
						 Price = as.numeric(rep(NA, len)),
						 Security = rep("NA", len),
						 Commission = as.numeric(rep(NA, len)))
  id <- 1
  for (j in 1:nrow(tab)) {
    curlen <- abs(tab$Volume[j])
	largetab$Time[id:(id+curlen-1)] <- tab$Time[j]
	largetab$Direction[id:(id+curlen-1)] <- tab$Direction[j]
	largetab$Price[id:(id+curlen-1)] <- tab$Price[j]
	largetab$Security[id:(id+curlen-1)] <- tab$Security[j]
	largetab$Commission[id:(id+curlen-1)] <- tab$Commission[j]
	id <- id + curlen
  }
 largetab
}
MatchTabs <- function(tab1, tab2, timeshift = 0.3) {
  tab1 <- as.data.table(as.data.frame(tab1))
  tab2 <- as.data.table(as.data.frame(tab2))
  tab1[, id := 1:nrow(tab1)]
  tab2[, matchedid := NA]
  tab1[, matchedid := NA]
  tab2[, id := 1:nrow(tab2)]
  tab1[, TimeNum := as.numeric(Time)]
  tab2[, TimeNum := as.numeric(Time)]
  for (j in 1:nrow(tab1)) {
#  j <- 2025
#  if (j==2025) {
#  print(tab1$TimeNum[j] - timeshift)
#  print(tab2$TimeNum[625])
#  print(tab2$TimeNum[625] >= tab1$TimeNum[j] - timeshift)
#  print(tab1[2025, ])
#  print(tab2[625, ])
#  }
 #   inds0 <- which((tab2$TimeNum >= tab1$TimeNum[j] - timeshift))
    inds <- which((tab2$TimeNum >= tab1$TimeNum[j] - timeshift) & (is.na(tab2$matchedid)) & (tab2$Direction != tab1$Direction[j]))
#	if (j == 2025) {
#	print(head(inds0))
#	print(head(inds))
#	}
	if (length(inds)>0) {
	  inds <- inds[1]
	  tab1$matchedid[j] <- inds
	  tab2$matchedid[inds] <- j
	}
 #  if (j >= 2025) {
 #      	print(tab1[2025, ])
 #       print(tab2[625, ])	
 #   stop()
 #   } else {
#print(j)
#	}
  }
  firstnotmatched <- tab1[is.na(matchedid), ]
  secondnotmatched <- tab2[is.na(matchedid), ]
  firstmatched <- tab1[!is.na(matchedid), ]
  secondmatched <- tab2[!is.na(matchedid), ]
  setkey(firstmatched, "id")
  setkey(secondmatched, "matchedid")
list(firstnotmatched = firstnotmatched,
     secondnotmatched = secondnotmatched,
	 matched = firstmatched[secondmatched, nomatch = 0],
	 firstmatched = firstmatched,
	 secondmatched = secondmatched)
}