# STATISZTIKAVERSENY | RStudio: Source vagy Ctrl+Shift+Enter
# Futtatás után a konzolba: reg("ber") vagy reg("ber", c("kor","tapasztalat"))
# Sorszámokkal: reg(4, c(1,2,3)). A grafikonok a Plots nyilaival lapozhatók.
Y <- NULL                   # pl. "ber" vagy 4. NULL esetén csak alapstatisztika
X <- NULL                   # alapból a többi kijelölt számoszlop, vagy c("kor","iskola")
kihagy <- NULL              # pl. c("ID","sorszam") a regresszióból
grafikon <- TRUE            # FALSE esetén nincs automatikus ábrázolás
# CSV-hez és a beépített diagnosztikához elég a szokásos R-telepítés.
proba <- FALSE              # TRUE esetén beépített példa
valtozok <- NULL            # mind, vagy pl. c("kor", "ber"), vagy c(2, 4)
csoport <- NULL             # pl. "megye"
kategoriak <- NULL          # számmal kódolt kategóriák, pl. c("nem", "azonosito")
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
adat <- if (proba) data.frame(kor=c(19,20,20,21,22,23,NA,70),
  pont=c(5,6,7,8,7,9,10,8), csapat=rep(c("A","B"),4)) else beolvas(file.choose())
if (!nrow(adat) || !ncol(adat)) stop("Nincs adat. Ellenőrizd a munkalapot!")
nevek <- trimws(names(adat))
ures <- is.na(nevek) | nevek==""
if (any(ures)) nevek[ures] <- paste0("oszlop",which(ures))
names(adat) <- make.unique(nevek)
print(data.frame(sorszam=seq_along(adat),nev=names(adat)))
if (ncol(adat)==1) message("Egy oszlop. Ha többet vártál, állítsd be az elválasztót!")
cat("\nSorok:",nrow(adat),"  Oszlopok:",ncol(adat),
    "  Ismétlődő teljes sorok az első után:",sum(duplicated(adat)),"\n")
print(head(adat,3))
index <- function(v) {
  if (is.null(v)) return(seq_along(adat))
  i <- if (is.numeric(v)) v else match(v,names(adat))
  if (!length(i) || anyNA(i) || any(i<1 | i>ncol(adat) | i!=floor(i))) {
    print(names(adat))
    stop("Ellenőrizd az oszlopnevet vagy sorszámot!")
  }
  unique(i)
}
if (length(kategoriak)) for (i in index(kategoriak)) adat[[i]] <- factor(adat[[i]])
for (i in seq_along(adat)) if (is.numeric(adat[[i]])) {
  x <- adat[[i]]
  if (any(is.infinite(x))) message(names(adat)[i],": a végtelen értékeket hiányzóként kezelem.")
  x[!is.finite(x)] <- NA
  adat[[i]] <- x
}

# MUTATÓK | mintaszórás és mintavariancia n-1 nevezővel
# A boxplot alapértelmezett bajuszain kívüli sorok. Ezeket nem töröljük.
kiugro <- function(x) {
  which(x %in% boxplot.stats(x,coef=1.5)$out)
}
mutatok <- function(x) {
  x <- x[!is.na(x)]
  n <- length(x)
  if (!n) return(c(n=0,atlag=NA,median=NA,szoras=NA,variancia=NA,
    min=NA,Q1=NA,Q3=NA,max=NA,terjedelem=NA,IQR=NA,CV_szazalek=NA,kiugro_db=0))
  q <- quantile(x,c(.25,.75),names=FALSE)
  c(n=n,atlag=mean(x),median=median(x),szoras=sd(x),variancia=var(x),
    min=min(x),Q1=q[1],Q3=q[2],max=max(x),terjedelem=diff(range(x)),
    IQR=diff(q),CV_szazalek=if(min(x)>=0 && mean(x)>0) 100*sd(x)/mean(x) else NA_real_,
    kiugro_db=length(kiugro(x)))
}
gyak <- function(v, top=15) {
  x <- adat[[index(v)]]
  t <- sort(table(as.character(x)),decreasing=TRUE)
  head(data.frame(ertek=names(t),db=as.integer(t),
    szazalek=round(100*as.numeric(t)/sum(t),2)),top)
}
elemzes <- function(v=NULL, bontas=NULL) {
  d <- adat[index(v)]
  info <- do.call(rbind,lapply(d,function(x) {
    y <- x[!is.na(x)]
    u <- unique(y)
    db <- tabulate(match(y,u))
    m <- if (length(db)) u[db==max(db)] else NULL
    data.frame(tip=class(x)[1],ervenyes=length(y),hiany=sum(is.na(x)),
      hiany_szazalek=round(100*mean(is.na(x)),2),kulonbozo=length(u),
      modusz=if (!length(db) || max(db)==1) "–" else
        paste0(paste(head(as.character(m),3),collapse=" / "),if(length(m)>3) " …" else ""),
      max_gyak=if(length(db)) max(db) else 0)
  }))
  cat("\nADATELLENŐRZÉS | a módusznál legfeljebb 3 holtversenyes érték\n")
  print(info)
  sz <- d[vapply(d,is.numeric,logical(1))]
  leiro <- NULL
  kilog <- data.frame(valtozo=character(),sor=integer(),ertek=numeric())
  if (length(sz)) {
    leiro <- do.call(rbind,lapply(sz,mutatok))
    cat("\nLEÍRÓ STATISZTIKA\n")
    print(round(leiro,4))
    for (nev in names(sz)) {
      i <- kiugro(sz[[nev]])
      if (length(i)) kilog <- rbind(kilog,data.frame(valtozo=nev,sor=i,ertek=sz[[nev]][i]))
    }
    cat("\nBOXPLOT | kiugró értékek száma:",nrow(kilog)," (első 15 találat)\n")
    if (nrow(kilog)) print(head(kilog,15),row.names=FALSE)
  }
  for (nev in names(d)[!vapply(d,is.numeric,logical(1)) | info$kulonbozo<=10]) {
    cat("\n",nev," | 15 leggyakoribb érték, % az érvényes válaszokból\n")
    print(gyak(nev),row.names=FALSE)
  }
  cs <- list()
  if (!is.null(bontas)) {
    j <- index(bontas)
    if (length(j)!=1) stop("Egy csoportosító oszlopot adj meg.")
    g <- adat[[j]]
    cat("\nBONTÁS:",names(adat)[j]," | hiányzó csoport nélkül\n")
    for (nev in setdiff(names(d),names(adat)[j])) {
      x <- d[[nev]]
      cat("\n",nev,"\n")
      if (is.numeric(x)) {
        cs[[nev]] <- do.call(rbind,lapply(split(x,g,drop=TRUE),mutatok))
        if (length(cs[[nev]])) print(round(cs[[nev]],3))
      } else {
        cs[[nev]] <- table(g,x)
        print(cs[[nev]])
        cat("Sorszázalékok az érvényes párokból\n")
        print(round(100*prop.table(cs[[nev]],1),2))
      }
    }
  }
  invisible(list(info=info,leiro=leiro,kiugrok=kilog,csoportok=cs))
}
abra <- function(v) {
  i <- index(v)
  if (length(i)!=1) stop("Egy oszlopot válassz!")
  x <- adat[[i]]
  nev <- names(adat)[i]
  if (all(is.na(x))) stop("Nincs érvényes érték.")
  if (is.numeric(x)) {
    regi <- par(mfrow=c(2,1),mar=c(4,4,2,1))
    on.exit(par(regi))
    hist(x,main=nev,xlab="",ylab="Gyakoriság",col="skyblue3",border="white")
    boxplot(x,horizontal=TRUE,col="orange",main="Dobozdiagram")
  } else {
    t <- gyak(i,10)
    barplot(t$db,names.arg=t$ertek,col="skyblue3",main=nev,las=2,cex.names=.75)
  }
}

if (proba) stopifnot(sum(is.na(adat$kor))==1, median(adat$kor,na.rm=TRUE)==21,
                      identical(kiugro(adat$kor),8L))
# GYORS PARANCSOK A KONZOLBA | a fájlt csak egyszer kell beolvasni
# names(adat)                       # oszlopnevek
# elemzes(2)                        # második oszlop
# elemzes(c("kor","pont"))          # két változó leírása
# elemzes("pont","csapat")          # pontszámok csapatonként
# gyak("kor", Inf)                  # teljes gyakorisági tábla
# abra("pont")                      # grafikon
# adat[kiugro(adat$kor), ,drop=FALSE] # kiugró értékű sorok
# View(eredmeny$leiro)              # az első elemzés táblája
# View(eredmeny$kiugrok)           # az összes kiugró adat sorszámmal

# ELOSZLÁSOK | A Plots panel nyilaival lapozhatsz.
# Újrarajzolás: eloszlasok() vagy pl. eloszlasok(c(1,3))
eloszlasok <- function(v=NULL) {
  for (i in index(v)) {
    nev <- names(adat)[i]
    x <- adat[[i]]
    x <- x[!is.na(x)]
    if (!length(x)) {
      message(nev, ": nincs ábrázolható érték.")
      next
    }
    tryCatch({
      if (is.numeric(x)) {
        abra(i)
      } else {
        t <- sort(table(as.character(x)), decreasing=TRUE)
        cim <- if (length(t)>15) paste(nev, "– 15 leggyakoribb érték") else nev
        barplot(head(t,15), main=cim, ylab="Gyakoriság", las=2,
                cex.names=.75, col="#269B91", border=NA)
      }
    }, error=function(e) message(nev, ": ", conditionMessage(e)))
  }
  invisible(NULL)
}

# KORRELÁCIÓS HŐTÉRKÉP | hoterkep() vagy hoterkep(c(2,4,6))
hoterkep <- function(v=NULL, d=adat[index(v)]) {
  d <- d[vapply(d,is.numeric,logical(1))]
  n <- ncol(d)
  if (n<2 || nrow(d)<2) {
    message("A hőtérképhez legalább két számoszlop és két sor kell.")
    return(invisible(NULL))
  }
  r <- suppressWarnings(cor(d, use="pairwise.complete.obs", method="pearson"))
  regi <- par(mar=c(6,6,3,1), xaxs="i", yaxs="i")
  on.exit(par(regi))
  szinek <- colorRampPalette(c("#B42337","#FFFFFF","#15579A"))(201)
  plot.new()
  plot.window(xlim=c(.5,n+.5),ylim=c(.5,n+.5))
  x <- rep(seq_len(n),each=n)
  y <- rep(n:1,n)
  z <- as.vector(r)
  szin <- szinek[1+round((z+1)*100)]
  szin[is.na(z)] <- "#D2D6DC"
  rect(x-.5,y-.5,x+.5,y+.5,col=szin,border=if(n<=40) "white" else NA)
  meret <- min(1,12/n,9/max(nchar(names(d))))
  axis(1,at=seq_len(n),labels=names(d),las=2,tick=FALSE,cex.axis=meret)
  axis(2,at=seq_len(n),labels=rev(names(d)),las=2,tick=FALSE,cex.axis=meret)
  if (n<=20) text(x,y,ifelse(is.na(z),"NA",sprintf("%.2f",z)),
                  cex=min(1,7/n),col=ifelse(!is.na(z) & abs(z)>.58,"white","#182433"))
  title("Korrelációs hőtérkép",line=1.5)
  mtext("Piros: -1     Fehér: 0     Kék: +1     Szürke: nincs érték",side=3,line=.25,cex=.75)
  invisible(r)
}

# LINEÁRIS REGRESSZIÓ ELŐKÉSZÍTÉSE | numerikus Y és numerikus X-ek
# ID-kat, kódokat, az Y-ból számolt változókat hagyd ki a magyarázók közül.
# Minden alábbi számítás ugyanazon teljes sorokon alapul.
reg <- function(y, x=NULL, rajz=grafikon) {
  j <- index(y)
  if (is.null(y) || length(j)!=1 || !is.numeric(adat[[j]]))
    stop("Egyetlen számszerű célváltozót adj meg.")
  ix <- if (is.null(x)) index(valtozok) else index(x)
  ix <- setdiff(ix,c(j,if(length(kihagy)) index(kihagy)))
  szam <- vapply(adat[ix],is.numeric,logical(1))
  if (any(!szam)) message("A numerikus vizsgálatból kimarad: ",
                          paste(names(adat)[ix[!szam]],collapse=", "))
  ix <- ix[szam]
  if (!length(ix)) stop("Nincs számszerű magyarázó változó.")
  d <- adat[ix]
  cel <- adat[[j]]
  nev <- names(adat)[j]
  cat("\nREGRESSZIÓ ELŐTT | Y =",nev,"\n")
  if (length(unique(na.omit(cel)))<2) stop("Y üres vagy konstans.")
  if (length(unique(na.omit(cel)))==2) message("Kétértékű Y esetén mérlegeld a logisztikus regressziót.")
  ok <- vapply(d,function(a) length(unique(a[!is.na(a)]))>1,logical(1))
  if (any(!ok)) message("Üres vagy konstans X kimarad: ",paste(names(d)[!ok],collapse=", "))
  d <- d[ok]
  if (!ncol(d)) stop("Nem maradt változó X.")
  sor <- which(!is.na(cel) & complete.cases(d))
  cat("Teljes sorok:",length(sor),"/",nrow(adat),"  Kiesik:",nrow(adat)-length(sor),"\n")
  if (length(sor)<2) stop("Kevés közös sor. Adj meg kevesebb X-et.")
  a <- cel[sor]
  d <- d[sor,,drop=FALSE]
  if (sd(a)==0) stop("A közös mintában Y konstans.")
  fix <- vapply(d,sd,numeric(1))==0
  if (any(fix)) stop("A közös mintában konstans, hagyd ki: ",paste(names(d)[fix],collapse=", "))
  p <- ncol(d)
  if (p>300) stop("Válassz legfeljebb 300 X-et a mátrix mérete miatt.")

  # VIF = 1 / tolerancia. Ezek tájékoztató határok.
  # VIF >= 5 vagy tolerancia <= 0,20 esetén ellenőrizd az átfedést.
  # VIF >= 10 vagy tolerancia <= 0,10 esetén különösen fontos a vizsgálat.
  # Ha az együtthatók instabilak, ellenőrizd a kódolást és az azonos
  # tartalmú X-eket. Összevonás vagy elhagyás csak szakmai indokkal.
  # A magas VIF önmagában nem indokolja egy fontos kontrollváltozó törlését.
  vif <- NULL
  if (nrow(d)<=p+1) {
    message("Nincs elég sor pozitív maradék szabadságfokhoz. Szűkítsd az X-ek körét.")
  } else {
    z <- scale(d)
    q <- qr(z)
    if (q$rank<p) {
      fugg <- q$pivot[seq.int(q$rank+1L,p)]
      message("Lineáris függőség vagy közel pontos egyezés. Egy lehetséges redundáns készlet: ",
              paste(names(d)[fugg],collapse=", "),". A VIF-táblát kihagytam.")
    } else {
      # A standardizált X-ek korrelációs mátrixa inverzének főátlója.
      ertek <- numeric(p)
      ertek[q$pivot] <- (nrow(z)-1)*rowSums(backsolve(qr.R(q),diag(p))^2)
      vif <- data.frame(X=names(d),VIF=ertek,tolerancia=1/ertek,
        jelzes=ifelse(ertek>=10,"magas",ifelse(ertek>=5,"vizsgáld meg","5 alatt")))
      cat("\nVIF | 5 és 10 tájékoztató küszöb, nincs automatikus törlés\n")
      print(vif,digits=4,row.names=FALSE)
    }
  }

  minta <- adat[sor,c(nev,names(d)),drop=FALSE]
  if (rajz) tryCatch(hoterkep(d=minta),error=function(e) message(conditionMessage(e)))
  invisible(list(VIF=vif,sorok=sor,minta=minta))
}

# CSAK MODELLILLESZTÉS UTÁN | hetero(modell)
# H0: a hibák feltételes varianciája állandó. H1: változik.
# A vízszintes tengely a becsült Y, a függőleges a maradék.
# Legyező alakú szóródás gyanús. Ívelt mintánál a függvényformát is ellenőrizd.
# p < 0,05 esetén 5%-on elvetjük H0-t. Ellenőrizd a modell alakját,
# független megfigyeléseknél mérlegelj HC3 robusztus standard hibákat:
# hc3(modell)
# A HC3 a következtetést korrigálja, a változó szórást nem szünteti meg.
# p >= 0,05 esetén nincs elég bizonyíték H0 ellen. Ez nem igazolja H0-t.
hetero <- function(modell, rajz=TRUE) {
  if (!inherits(modell,"lm") || inherits(modell,c("glm","mlm")) ||
      !is.null(modell$weights) || attr(terms(modell),"intercept")!=1)
    stop("Súlyozatlan, konstans tagot tartalmazó lm modell szükséges egy Y-nal.")
  z <- model.matrix(modell)
  e <- modell$residuals
  f <- modell$fitted.values
  if (modell$rank<2 || modell$df.residual<1 || modell$rank<ncol(z))
    stop("Ellenőrizd a modell rangját, a magyarázókat és a szabadságfokot.")
  if (rajz) tryCatch({
    plot(f,e,pch=16,col="#24679788",xlab="Becsült érték",ylab="Maradéktag",
         main="Maradékok a becsült értékek függvényében")
    abline(h=0,lty=2,lwd=2,col="#B42337")
  },error=function(err) message(conditionMessage(err)))
  # Studentizált Breusch–Pagan-próba (Koenker), segédregresszió az eredeti X-ekkel.
  # BP = n * R² a négyzetes maradékok segédregressziójából.
  w <- e^2 - mean(e^2)
  if (sum(w^2)<=.Machine$double.eps*sum(e^4) ||
      sum(e^2)<=.Machine$double.eps*sum((f-mean(f))^2))
    stop("Tökéletes illeszkedés vagy közel állandó négyzetes maradék.")
  bp <- length(e)*sum(lm.fit(z,w)$fitted.values^2)/sum(w^2)
  df <- modell$rank-1L
  p <- pchisq(bp,df,lower.tail=FALSE)
  teszt <- data.frame(BP=bp,df=df,p_ertek=p)
  cat("\nStudentizált Breusch–Pagan-próba (Koenker)\n")
  print(teszt,row.names=FALSE)
  message(if (p<.05) "5%-on heteroszkedaszticitásra utaló eredmény."
          else "5%-on nem vetjük el az állandó hibavarianciát.")
  invisible(teszt)
}

# INDÍTÁS --------------------------------------------------------------
eredmeny <- elemzes(valtozok,csoport)
if (grafikon) eloszlasok(valtozok)
vizsgalat <- NULL
if (proba) {
  vizsgalat <- reg("pont","kor")
  stopifnot(length(vizsgalat$sorok)==7,abs(vizsgalat$VIF$VIF[1]-1)<1e-8)
  hetero(lm(pont ~ kor, data=adat),rajz=grafikon)
} else if (!is.null(Y)) {
  vizsgalat <- reg(Y,X)
} else {
  if (grafikon) tryCatch(hoterkep(valtozok),error=function(e) message(conditionMessage(e)))
  cat("\nPélda a konzolban: vizsgalat <- reg(3, c(1,2))\n")
}
# A következő két sort csak akkor futtasd, ha már kiválasztottad a modellt.
# A minta első oszlopa az Y, a többi az X. A képletet át is írhatod.
# modell <- lm(reformulate(".",response=as.name(names(vizsgalat$minta)[1])), data=vizsgalat$minta)
# hetero(modell)
# Saját modell esetén például:
# modell <- lm(ber ~ kor + tapasztalat, data=adat)
# hetero(modell)

# Robusztus HC3 standard hibák külön csomag nélkül. Használat: hc3(modell)
hc3 <- function(modell) {
  if (!inherits(modell,"lm") || inherits(modell,c("glm","mlm")) ||
      !is.null(modell$weights) || modell$df.residual<1)
    stop("Egyszerű súlyozatlan lm modell szükséges pozitív szabadságfokkal.")
  z <- model.matrix(modell)
  q <- qr(z)
  if (q$rank<ncol(z)) stop("Lineárisan függő magyarázók.")
  Q <- qr.Q(q)
  h <- rowSums(Q^2)
  if (any(h>=1-1e-10)) stop("Egységnyi hatásérték mellett a HC3 nem számítható.")
  B <- backsolve(qr.R(q),t(Q))
  se <- sqrt(rowSums(sweep(B,2,modell$residuals/(1-h),"*")^2))[order(q$pivot)]
  b <- coef(modell)
  data.frame(becsles=b,HC3=se,t=b/se,p_ertek=2*pt(-abs(b/se),modell$df.residual))
}
