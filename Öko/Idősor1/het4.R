setwd("C:/Users/csiko/Egyetem/4. félév/Idősor1")

#facebook előző
library(readxl)
FB <- read_excel("FacebookMobilityData.xlsx")
#ez már egy index, 2020 februárjának egy átlagos napjához
#viszonyítjuk az adott nap mobilitását
library(ggplot2)
ggplot(FB, aes(x=Date, y=FacebookMobility))+geom_line()+theme_minimal()+
  geom_hline(yintercept = 0, color="red", size=1)

#lerövidítjuk a vizsgálati időszakot
FB$Date <- as.Date(FB$Date)
FB2 <- FB[FB$Date>="2020-3-20"&
            FB$Date<="2020-12-31",]
ggplot(FB2, aes(x=Date, y=FacebookMobility))+geom_line()+theme_minimal()+
  geom_hline(yintercept = 0, color="red", size=1)
#kvadratikusnak tűnik a trend
#napi szezonalitás van benne

#illeszteni fogunk egy kvadratikus trendet
#Yt=B0+B1*t+N2*t^2+ut
FB2$t <- 1:nrow(FB2)

kvadratikus <- lm(FacebookMobility~t+I(t^2), data=FB2)
summary(kvadratikus)
ggplot(FB2, aes(x=Date))+
  geom_line(aes(y=FacebookMobility, color="valós"))+
  geom_line(aes(y=kvadratikus$fitted.values, color="trend"))+
  theme_minimal()

#facebook folytatás
#napi szezonalitás becslése
FB2$napok <- weekdays(FB2$Date)
FB2$napok <- as.factor(FB2$napok)

#modell becslése
kvad_szezondummy <- lm(FacebookMobility~t+I(t^2)+napok, data=FB2)
#amit itt kapunk, az nem az additív modell szezonális eltéréseit mutatja
#hanem egy referencia kategóriához (csütörtök) viszonyít
summary(kvad_szezondummy)
round(kvad_szezondummy$coefficients,5)
#Yt=-0,393+0,0058*5-0,00002*t^2+0,0047*hétfő+0,0085*kedd+...+ut
#a szombati napokon a mobilitási index értéke átlagosan 3,4%ponttal
#nagyobb a csütörtöki napokhoz viszonyítva cp
#csak hétvégén látunk szignifikáns hatást

#hogyan tudjuk megbecsülni a klasszikus additív modellt?
#kontraszt kódolást fogunk alkalmazni
#megnézzük, hogy jelenleg hogyan van kódolva a napok változó
#angolban ez effect coding, a contrast coding egy gyűjtőnév
contrasts(FB2$napok)
#szimpla dummy kódolású a változó csütörtök referenciával

#nézzük meg, hogyan nézne ki egy kontraszt mátrix
contr.sum(7)
#7 nap van, látszik, hogy a mátrixban 7 sor van, de csak 6 oszlop
#ezt a mátrixot elmentjük és feltöltjük a hét napjaival
kontrasztmatrix <- contr.sum(7)

#elnevezzük a sorokat a dummy mátrix sorai alapján
rownames(kontrasztmatrix) <- rownames(contrasts(FB2$napok))
kontrasztmatrix
#oszlopok elnevezése
colnames(kontrasztmatrix) <- c("csütörtök", "hétfő", "kedd", "péntek",
                               "szerda", "szombat")
kontrasztmatrix
#vasárnap kapta a -1 értékeket, ő nem fog szerepelni a modellben
#de bármikor ki tudjuk számolni az értékét
#B0 a főátlag itt

#napok változó kódolását lecseréljük erre a kontraszt mátrixra
contrasts(FB2$napok) <- kontrasztmatrix
contrasts(FB2$napok)
#örülünk, átkódolta

#futtatunk akkor egy valódi additív modellt
kontrasztmodell <- lm(FacebookMobility~t+I(t^2)+napok, data=FB2)
summary(kontrasztmodell)
round(kontrasztmodell$coefficients,5)
#a szombati napokon a mobilitási index értéke átlagosan 2,2%ponttal
#magasabb, mint a trend szerinti érték (főátlag) cp

#innen a vasárnapi nap hatását ki tudjuk számítani
#napok paraméterei azt mutatják, hogy az adott nap átlagosan mennyivel
#tér el a főátlagtól
#6 nap itt van az outputban, a vasárnap kimaradt, de tudjuk,
#hogy az átlagtól vett eltérések összege nullára zár
#akkor maradékelven kiszámítható a vasárnap Béta paramétere is
vasarnap <- -sum(kontrasztmodell$coefficients[4:9])
vasarnap
#ez a főátlagtól vett átlagos eltérés

#kiszámoljuk a vizsgálati időszakra a vasárnapi mobilitási index
#átlagos értékét, ezt csoportátlagnak neveznénk
csoportatlag_vasarnap <- kontrasztmodell$coefficients[1]+vasarnap
csoportatlag_vasarnap
#csoportátlag=főátlag(B0)+átlagtól vett eltérés(Bvasárnap)
#-36,2% (százalékok átlaga)
#a vizsgált időszakban vasárnaponként a mobilitási index átlagos értéke
#-36,2%
#ez azt jelenti, hogy a vizsgált időszakban a mobilitási index értéke
#vasárnapi napokon átlagosan 36,2%-kal alacsonyabb
#egy átlagos februári naphoz képest (2020-ban)

####Feloldjuk a korlátozást, március 20-tól mindent vizsgálunk
FB3 <- FB[FB$Date>="2020-03-20",]
ggplot(FB3, aes(x=Date, y=FacebookMobility))+geom_line()+theme_minimal()+
  geom_hline(yintercept = 0, color="red", size=1)
#mit csináljunk vele?
#milyen trend illene rá?
#lehetne akár köbös
#otthon, meg is nézhetjük, hogy semmi értelme nincs
#nagyon kicsi esélyt látunk arra, hogy a vizsgálati időszak után
#fennmarad egy köbös trend
#asztro tv gerincműtét

#írjuk le máshogy
#felszabdaljuk 3 szakaszra, növekvő-csökkenő-növekvő

#lineáris trend
FB3$t <- 1:nrow(FB3)

#felbontjuk 3 szakaszra az idősort
FB3$szakasz <- "1.szakasz"
FB3$szakasz[FB3$Date>"2020-07-25"&
              FB3$Date<="2021-01-02"] <- "2.szakasz"
FB3$szakasz[FB3$Date>"2021-01-02"] <- "3.szakasz"

#faktorrá alakítjuk ezt a változót
FB3$szakasz <- as.factor(FB3$szakasz)

#trendtörés modellt építünk
trendtores <- lm(FacebookMobility~t+szakasz, data=FB3)
summary(trendtores)
#nem igazán néz ki jól
ggplot(FB3, aes(x=Date))+
  geom_line(aes(y=FacebookMobility, color="Valós"))+
  geom_line(aes(y=trendtores$fitted.values, color="Trend"))+
  theme_minimal()+
  geom_hline(yintercept = 0, color="red", size=1)
#megépítjük a helyes modellt, már interakcióval, hogy
#a trend meredeksége eltérjen az interakciókon
trendtores <- lm(FacebookMobility~t+szakasz+t*szakasz, data=FB3)
summary(trendtores)
ggplot(FB3, aes(x=Date))+
  geom_line(aes(y=FacebookMobility, color="Valós"))+
  geom_line(aes(y=trendtores$fitted.values, color="Trend"))+
  theme_minimal()
#Yt=-0,343+0,0037*t+0,744*szakasz2-0,131*szakasz3-0,0058*t*szakasz2
#-0,0026*t*szakasz3+ut
#Baj van? Mi azt mondtuk, hogy növekvő-csökkenő-növekvő a trend
#A meredekség esetén a t szerinti marginális hatás kell
#t szerinti parciális derivált: 0,0037-0,0058*szakasz2-0,0026*szakasz3
#1. szakasz meredeksége: 0,0037
#2. szakasz meredeksége: 0,0037-0,0058=-0,0021
#3. szakasz meredeksége: 0,0037-0,0026=+0,0011



####################Pluszpontért############
#napi szezonalitás kontraszt kódolással
FB3$napok <- weekdays(FB3$Date)
FB3$napok <- as.factor(FB3$napok)
contrasts(FB3$napok) <- kontrasztmatrix
contrasts(FB3$napok)
trendtores2 <- lm(FacebookMobility~t+szakasz+t*szakasz+napok, data=FB3)
summary(trendtores2)
ggplot(FB3, aes(x=Date))+
  geom_line(aes(y=FacebookMobility, color="Valós"))+
  geom_line(aes(y=trendtores2$fitted.values, color="Trend"))+
  theme_minimal()
#eddig jól néz ez ki
#most az ünnepnapok hatását is bele akarjuk rakni
#létrehozzuk az ünnepnapok listáját
FB3$unnepnap <- ifelse(
    FB3$Date == as.Date("2020-04-10") |
    FB3$Date == as.Date("2020-04-13") |
    FB3$Date == as.Date("2020-05-01") |
    FB3$Date == as.Date("2020-06-01") |
    FB3$Date == as.Date("2020-08-20") |
    FB3$Date == as.Date("2020-10-23") |
    FB3$Date == as.Date("2020-11-01") |
    FB3$Date == as.Date("2020-12-24") |
    FB3$Date == as.Date("2020-12-25") |
    FB3$Date == as.Date("2020-12-26") |
    FB3$Date == as.Date("2021-01-01"), 1, 0)
FB3$unnepnap <- as.factor(FB3$unnepnap)
#beletesszük a modellbe az ünnepnapokat
trendtores3 <- lm(FacebookMobility~t+szakasz+t*szakasz+napok+unnepnap, data=FB3)
summary(trendtores3)
ggplot(FB3, aes(x=Date))+
  geom_line(aes(y=FacebookMobility, color="Valós"))+
  geom_line(aes(y=trendtores3$fitted.values, color="Trend"))+
  theme_minimal()
#gyönyörűen látszik, hogy megjelenik az ünnepnapok hatása