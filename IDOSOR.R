# ARMA | idősorvizsgálat modellillesztés előtt. RStudio: Ctrl+Shift+Enter
# Egyszer, internet mellett a konzolban: install.packages("tseries")
# A többi vizsgálat CSV-ből tseries nélkül is működik.
if (!requireNamespace("tseries",quietly=TRUE))
  message('Hiányzik a tseries. ADF és KPSS nélkül folytatom. Telepítés: install.packages("tseries")')
proba <- FALSE              # TRUE: beépített havi példa
valtozo <- NULL             # NULL: listából választasz, vagy pl. "ar", 2
ido <- NULL                 # pl. "datum" vagy 1. NULL: a sorok már időrendben állnak!
periodus <- 1               # éves 1, negyedéves 4, havi 12, napi heti ciklussal 7
logaritmus <- FALSE         # TRUE: csak pozitív értékeknél, ha a szórás a szinttel nő
masodik <- FALSE            # TRUE: második differencia is, ha az első még nem stacionárius
grafikon <- TRUE
lap <- 1                    # Excel munkalap száma vagy neve
elvalaszto <- NULL          # automatikus, vagy pl. ";" vagy ","
tizedes <- NULL             # automatikus, vagy "." vagy ","
kodolas <- NULL             # automatikus, vagy pl. "CP1250"
hiany <- c("", "NA", "N/A", "NULL", "...")

# BEOLVASÁS --------------------------------------------------------------
beolvas <- function(f) {
  ext <- tolower(tools::file_ext(f))
  if (ext %in% c("xlsx","xls")) {
    if (!requireNamespace("readxl", quietly=TRUE))
      stop("Excelből mentsd a munkalapot CSV UTF-8 formátumba, majd válaszd ki a CSV-t.")
    return(as.data.frame(readxl::read_excel(f, sheet=lap, na=hiany)))
  }
  if (ext=="rds") return(as.data.frame(readRDS(f)))
  sor <- readLines(f, n=100, warn=FALSE)
  if (!length(sor)) stop("Üres fájl.")
  enc <- kodolas
  if (is.null(enc)) enc <- if (all(validUTF8(sor))) "UTF-8" else "CP1250"
  fej <- iconv(sor[1], from=enc, to="UTF-8", sub="?")
  sep <- elvalaszto
  if (is.null(sep)) {
    jelek <- c(";", "\t", ",", "|")
    db <- sapply(jelek, function(j) length(strsplit(gsub('"[^"]*"', '', fej),j,fixed=TRUE)[[1]]))
    sep <- jelek[which.max(db)]
  }
  d <- read.table(f, header=TRUE, sep=sep, quote='"', comment.char="",
                  fileEncoding=enc, check.names=FALSE, na.strings=hiany,
                  colClasses="character", row.names=NULL, strip.white=TRUE)
  names(d)[1] <- sub("^\uFEFF","",names(d)[1])
  d[] <- lapply(d, function(x) {
    x <- trimws(x)
    x[x %in% hiany] <- NA
    if (all(is.na(x))) return(x)
    dec <- tizedes
    if (is.null(dec)) dec <- if (any(grepl("^[+-]?[0-9]*,[0-9]+$",x))) "," else "."
    if (any(grepl("^0[0-9]+$",x))) return(x) # pl. 0012 azonosító
    type.convert(x, as.is=TRUE, dec=dec, na.strings=hiany)
  })
  d
}

# ADF H0: egységgyök. A tseries konstanssal és lineáris trenddel számol.
# KPSS H0: Level = szintstacionaritás, Trend = trendstacionaritás.
# Mindhárom próbánál p < 0,05 esetén vetjük el az adott H0-t.
# A táblázat határán a tseries figyelmeztet, ha a tényleges p kisebb vagy nagyobb.
teszt <- function(x,nev) {
  if (length(x)<15 || sd(x)==0) return(NULL)
  probak <- list(ADF=tseries::adf.test(x,alternative="stationary"),
                 KPSS_szint=tseries::kpss.test(x,null="Level"),
                 KPSS_trend=tseries::kpss.test(x,null="Trend"))
  do.call(rbind,lapply(names(probak),function(k) {
    t <- probak[[k]]
    data.frame(sor=nev,proba=k,statisztika=as.numeric(t$statistic),
               lag=as.numeric(t$parameter),p_ertek=t$p.value,
               H0_5_szazalek=ifelse(t$p.value<0.05,"elvetjük","nem vetjük el"))
  }))
}

# ACF, PACF: a vízszintes tengely megfigyelési lépésekben értendő.
# Stacionárius soron a PACF p után levág, ACF lecseng -> AR(p) jelölt.
# ACF q után levág, PACF lecseng -> MA(q) jelölt. Mindkettő lecseng -> ARMA is lehet.
# Egyetlen sávon kívüli tüske alapján ne dönts. Szezonális csúcsok: s, 2s, 3s.
parabra <- function(lista) {
  regi <- par(mfrow=c(1,2),mar=c(4,3.8,3,1),mgp=c(2.2,.7,0))
  on.exit(par(regi))
  for (tip in c("sor","ACF","PACF")) for (i in seq_along(lista)) {
    x <- lista[[i]]
    cim <- names(lista)[i]
    if (tip=="sor") {
      plot(x,type="l",main=cim,xlab="Időlépés",ylab="Érték",col="#14688C",lwd=1.5)
      abline(h=mean(x),lty=2,col="#C45328")
    } else if (sd(x)==0) {
      plot.new()
      title(cim)
      text(.5,.5,"Konstans sor")
    } else {
      fun <- if(tip=="ACF") acf else pacf
      fun(x,lag.max=min(length(x)-1, max(20,2*attr(lista,"s"))),
          main=paste(tip,cim),xlab="Késleltetés",col="#14688C",lwd=2)
    }
  }
}

arma <- function(v, s=periodus, id=ido, logol=logaritmus, d2=masodik, rajz=grafikon) {
  if (length(s)!=1 || !is.finite(s) || s<1 || s!=floor(s)) stop("Egész, pozitív periódust adj meg.")
  oszlop <- function(k) {
    j <- if(is.numeric(k)) k else match(k,names(adat))
    if(length(j)!=1 || is.na(j) || j<1 || j>ncol(adat) || j!=floor(j)) stop("Hibás oszlopnév vagy sorszám.")
    j
  }
  j <- oszlop(v)
  x <- adat[[j]]
  if (!is.numeric(x)) stop("Számoszlop kell. Ellenőrizd a tizedesjelet.")
  if (!is.null(id)) {
    t <- adat[[oszlop(id)]]
    if (is.character(t)) {
      if (all(grepl("^[0-9]{4}-[0-9]{2}$",t))) t <- paste0(t,"-01")
      t <- as.Date(t,format="%Y-%m-%d")
    }
    if (anyNA(t) || anyDuplicated(t)) stop("Hiányzó, ismételt vagy hibás időpont. Használj ISO dátumot vagy számszerű időindexet.")
    o <- order(t)
    x <- x[o]
    t <- t[o]
    u <- as.numeric(t)
    naptari <- FALSE
    if (inherits(t,c("Date","POSIXt")) && s %in% c(1,4,12)) {
      honap <- 12*as.numeric(format(t,"%Y"))+as.numeric(format(t,"%m"))
      naptari <- !anyDuplicated(honap)
      if (naptari) u <- honap/(12/s)
    }
    if (length(u)>1 && (any(abs(diff(u)-diff(u)[1])>1e-7) ||
        (naptari && any(abs(diff(u)-1)>1e-7))))
      stop("Nem egyenletes időközök. Ellenőrizd a hiányzó időpontokat és a periódust.")
    cat("Időszak:",as.character(t[1]),"–",as.character(t[length(t)]),"\n")
  } else message("A sorok sorrendjét használom. Ellenőrizd az időrendet és a kimaradt időpontokat!")
  if (any(!is.finite(x))) stop("Hiányzó vagy végtelen érték a rendezett sorban: ",paste(head(which(!is.finite(x)),10),collapse=", "))
  if (length(x)<4 || sd(x)==0) stop("Legalább négy adat és nem konstans sor kell.")
  if (logol && any(x<=0)) stop("Logaritmushoz minden érték legyen pozitív.")
  x <- if(logol) log(as.numeric(x)) else as.numeric(x)
  cat("\n",names(adat)[j]," | periódus:",s,if(logol) " | logaritmikus skála" else "", "\n")
  L <- list(szint=x, D1=diff(x))
  if (d2) L$D2 <- diff(x,differences=2)
  if (s>1 && length(x)>=2*s+1) L$szezonalis <- diff(x,lag=s)
  if (s>1 && length(x)<2*s+1) message("Kevés adat a szezonális felbontáshoz.")
  # Ljung–Box H0: az első h autokorreláció mind nulla. Nem egységgyökteszt.
  # p < 0,05 esetén van jele autokorrelációnak. Trendet tartalmazó szinten óvatosan!
  alap <- t(vapply(L,function(y) {
    h <- min(max(10,2*s),floor(length(y)/5))
    p <- if(h>0 && sd(y)>0) Box.test(y,lag=h,type="Ljung-Box")$p.value else NA_real_
    c(n=length(y),atlag=mean(y),szoras=sd(y),min=min(y),max=max(y),LB_lag=h,LB_p=p)
  },numeric(7)))
  colnames(alap) <- c("n","atlag","szoras","min","max","LB_lag","LB_p")
  print(alap,digits=4)
  tabla <- NULL
  if (requireNamespace("tseries",quietly=TRUE)) {
    tabla <- do.call(rbind,lapply(names(L),function(nm)
      tryCatch(teszt(L[[nm]],nm),error=function(e) {message(nm,": ",conditionMessage(e));NULL})))
    if (!is.null(tabla)) {
      cat("\nADF H0: egységgyök. KPSS H0: szint- vagy trendstacionaritás.\n")
      print(tabla,digits=4,row.names=FALSE)
    }
  }
  if (any(lengths(L)<15)) message("15 adat alatt a szkript kihagyja az ADF és KPSS próbákat. Kis mintán gyenge a tesztek ereje.")
  if (any(vapply(L,sd,numeric(1))==0)) message("Konstans transzformált soron nincs stacionaritási teszt.")
  if (rajz) tryCatch({
    parabra(structure(L[1:2],s=s))
    if (length(L)>2) parabra(structure(L[3:length(L)],s=s))
    if (!is.null(L$szezonalis)) plot(stl(ts(x,frequency=s),s.window="periodic",robust=TRUE))
  },error=function(e) message("Ábrahiba. Nagyítsd a Plots panelt. ",conditionMessage(e)))
  invisible(list(sorok=L,leiro=alap,tesztek=tabla))
}

# DÖNTÉSI SEGÉDLET
# Szint konstans mellett stacionárius lehet -> d=0, ARMA(p,q) jelölt.
# Csak trend mellett stacionárius -> vizsgáld a determinisztikus trend leválasztását.
# Szinten egységgyök gyanú, D1 konstans mellett stacionárius -> I(1) jelölt,
# az eredeti sorra ARIMA(p,1,q), vagy a D1-re ARMA(p,q). Ne differenciálj kétszer!
# D1-ben erős negatív első ACF túlzott differenciálásra is utalhat.
# Eltérő tesztek: nézd meg a töréseket, trendet, szezonhatást és késleltetést.
# A szezonális differencia külön alternatíva, nem automatikus D=1 javaslat.

if (proba) {
  adat <- data.frame(honap=seq_along(AirPassengers),utas=as.numeric(AirPassengers))
  eredmeny <- arma("utas",12,id="honap",logol=TRUE)
  stopifnot(length(eredmeny$sorok$D1)==143,length(eredmeny$sorok$szezonalis)==132)
  if (requireNamespace("tseries",quietly=TRUE))
    stopifnot(!is.null(eredmeny$tesztek),nrow(eredmeny$tesztek)==9L)
} else {
  adat <- beolvas(file.choose())
  names(adat) <- make.unique(trimws(names(adat)))
  print(data.frame(sorszam=seq_along(adat),nev=names(adat)))
  if (is.null(valtozo)) {
    valtozo <- menu(names(adat),title="Melyik idősort vizsgáljam?")
    if (valtozo==0) stop("Nem választottál oszlopot.")
  }
  eredmeny <- arma(valtozo)
}
# Új vizsgálat újraolvasás nélkül:
# eredmeny <- arma(2, s=12, id=1)
# eredmeny <- arma("GDP", s=4, id="datum", logol=TRUE, d2=TRUE)
# eredmeny$tesztek
# eredmeny$sorok$D1

# MODELLILLESZTÉS UTÁN | Engle-féle ARCH-LM-próba, alap R-ben
# Először ellenőrizd a maradékok ACF-jét. Ha még van autokorreláció,
# vizsgáld felül az ARMA-részt, majd az új maradékokon ismételd a próbát.
# H0: az első q késleltetésen nincs ARCH-hatás.
# H1: legalább egy késleltetett maradéknégyzet együtthatója nem nulla.
# A függvény maga négyzetre emeli a maradékokat.
arch <- function(modell, q=5, rajz=grafikon) {
  e <- as.numeric(residuals(modell))
  if (length(q)!=1 || !is.numeric(q) || !is.finite(q) || q<1 || q!=floor(q))
    stop("q pozitív egész késleltetésszám legyen.")
  if (length(e)<=2*q+1) stop("Kevés maradék. Válassz kisebb q-t.")
  if (any(!is.finite(e))) stop("Hiányzó maradék. Ellenőrizd az idősort.")
  if (length(e)<5*(q+1)) message("Kis minta a késleltetésekhez képest. A p-érték közelítő.")
  z <- embed(e^2,q+1)
  y <- z[,1]
  if (sd(y)==0) stop("A maradéknégyzetek konstansak.")
  seged <- lm.fit(cbind(1,z[,-1,drop=FALSE]),y)
  if (seged$rank<q+1) stop("A segédregresszió nem teljes rangú. Csökkentsd q-t.")
  r2 <- max(0,1-sum(seged$residuals^2)/sum((y-mean(y))^2))
  LM <- nrow(z)*r2
  p <- pchisq(LM,df=q,lower.tail=FALSE)
  tabla <- data.frame(n=nrow(z),LM=LM,df=q,p_ertek=p)
  print(tabla,row.names=FALSE)
  if (p<0.05) {
    message("5%-on elvetjük H0-t. ARCH-hatásra utaló eredmény. Mérlegelj ARCH/GARCH modellt.")
  } else {
    message("5%-on nem vetjük el H0-t. A vizsgált késleltetéseken nincs elég bizonyíték ARCH-hatásra.")
  }
  if (rajz) tryCatch({
    regi <- par(mfrow=c(1,2),mar=c(4,4,3,1))
    on.exit(par(regi))
    acf(e,main="Maradékok ACF-je",xlab="Késleltetés")
    acf(e^2,main="Négyzetes maradékok ACF-je",xlab="Késleltetés")
  },error=function(err) message(conditionMessage(err)))
  invisible(tabla)
}
# Csak példa, a p,d,q értékeit a saját idősorodhoz válaszd!
# modell <- arima(eredmeny$sorok$szint, order=c(1,1,1))
# arch(modell, q=5)  # itt q az ARCH-próba késleltetéseinek száma, nem az MA rendje
# Ha már D1-et modellezed, a differenciálás rendje legyen 0:
# modell <- arima(eredmeny$sorok$D1, order=c(1,0,1))
# arch(modell)
if (proba) {
  pelda_modell <- arima(eredmeny$sorok$szint,order=c(0,1,1))
  pelda_arch <- arch(pelda_modell)
  stopifnot(pelda_arch$p_ertek>=0,pelda_arch$p_ertek<=1)
}
