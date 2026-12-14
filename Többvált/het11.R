setwd("C:/Users/csiko/Egyetem/5. félév/Többvált")

##A gyakorlat során az alábbi csomagokat fogjuk használni:
install.packages('BradleyTerry2')
library(BradleyTerry2)
install.packages("qvcalc")
library(qvcalc)
install.packages("readxl")
library(readxl)
install.packages("comperank")
library(comperank)
install.packages("elo")
library(elo)
install.packages("fitzRoy")
library(fitzRoy)
install.packages("tidymodels")
library(tidymodels)
#--------------------------------------------------------------------------------------
###1. példa: Statisztikai folyóiratok hivatkozásai###
data("citations", package = "BradleyTerry2")
citations

#A sorbeli folyóiratra hányszor hivatkozott az oszlopbeli folyóirat

#A countsToBinomial függvény segítségével páronkénti adatokat hozunk létre data frame formátumban
citations.sf <- countsToBinomial(citations)
citations.sf

#A függvény default módon sporteredményekhez hasonlóan kezeli a beadott adatokat, ami az elnevezéseken erősen látszódik

#Cseréljük most ki a player1, player2 elnevezéseket
names(citations.sf)[1:2] <- c("journal1", "journal2")
citations.sf

#Bradley-Terry modell építése a hivatkozásokra
citeModel <- BTm(cbind(win1, win2), journal1, journal2, ~ journal, id = "journal", data = citations.sf)
citeModel

#A Biometrika folyóirathoz tartozó várható értéket 0-n rögzítettük, a többi folyóirat "erősségét" (hivatkozottságát)
#láthatjuk ehhez képest

#A várható értékeket és a hozzájuk tartozó standard hibákat külön függvénnyel is lekérhetjük
BTabilities(citeModel)

#Így egyértelműbb, hogy melyik folyóirat (alternatíva, játékos, csapat, versenyző, stb.) volt a referencia kategória

#A summary függvénnyel pedig részletesebb outputot kapunk a logisztikus regressziónkról
summary(citeModel)

#Referencia kategória módosítása
update(citeModel, refcat = "JASA")

#Valószínűségek számítása: mekkora a valószínűsége, hogy a sorban lévő folyóirat "legyőzi" az oszlopban lévőt
#Esetünkben: mekkora a valószínűsége, hogy egy hivatkozás a két folyóirat között a sorbeli folyóiratra vonatkozik
#az oszlopbeli folyóiratból
alpha <- exp(BTabilities(citeModel)[,1])
alpha/outer(alpha, alpha, "+")


#Thurstone modell (probit) építése a hivatkozásokra (standard normális eloszlás feltételezése)
citeModel2 <- BTm(cbind(win1, win2), journal1, journal2, ~ journal, id = "journal",family = binomial(link = "probit"), data = citations.sf)
citeModel2
summary(citeModel2)

#Együtthatók és standard hibák
BTabilities(citeModel2)

#Cauchit modell építése a hivatkozásokra (Cauchy eloszlás feltételezése)
citeModel3 <- BTm(cbind(win1, win2), journal1, journal2, ~ journal, id = "journal",family = binomial(link = "cauchit"), data = citations.sf)
citeModel3
summary(citeModel3)

#Együtthatók és standard hibák
BTabilities(citeModel3)

#A package ezt a háromfajta modellt tudja kezelni (logit, probit, cauchit), melyek közül a logit (eredeti Bradley-Terry)
#a legnépszerűbb
#-------------------------------------------------------------------------------------------------------------------
###2. példa: Baseball eredmények###

#Adatok betöltése (1987-es MLB szezon eredményei 7 csapat között)
data("baseball", package = "BradleyTerry2")

#Az első néhány összehasonlítás:
head(baseball)

#A hazai és vendég csapat, illetve a győzelmek száma van megadva a data frame-ben

#Bradley-Terry modell építése
baseballModel1 <- BTm(cbind(home.wins, away.wins), home.team, away.team, data = baseball, id = "team")
baseballModel1
summary(baseballModel1)

#A becsült együtthatók és standard hibák
BTabilities(baseballModel1)

#Az eredmények most különböznek a korábbiaktól, egy fontos külső faktor,
#hogy otthon vagy idegenben játszott éppen az adott csapat

#Definiáljunk indikátor változókat a hazai, illetve idegenbeli csapatokra
baseball$home.team <- data.frame(team = baseball$home.team, at.home = 1)
baseball$away.team <- data.frame(team = baseball$away.team, at.home = 0)

#Építsük be ezt is a modellünkbe, és vizsgáljuk meg az így kapott eredményeket
baseballModel2 <- update(baseballModel1, formula = ~ team + at.home)
baseballModel2
summary(baseballModel2)

#A hazai pálya hatása szignifikáns
#Persze fontos kérdés, hogy melyik a referencia kategóriánk, illetve azon is el lehet gondolkozni, hogy minden
#csapatnak ugyanolyan nagy előnyt jelent-e a hazai pálya


#A várható értékek és a hozzájuk tartozó standard hibák
BTabilities(baseballModel2)

#A qvcalc package segítségével konfidencia intervallumokat is készíthetünk, úgynevezett kvázi standard hibák alapján
baseball.qv <- qvcalc(BTabilities(baseballModel2))
plot(baseball.qv, levelNames = c("Bal", "Bos", "Cle", "Det", "Mil", "NY", "Tor"))

#--------------------------------------------------------------------------------------------------------------------------
############################
#WTA - Bradley-Terry modell#
############################

#Beolvassuk az adatokat a WTA.xlsx fajlbol (a hianyzo ertekeket ebben N jelöli)
WTA <- read_excel("WTA.xlsx")


#A jatekosok neve faktor valtozo kell legyen egységes szintekkel
WTA$Player1<-as.factor(WTA$Player1)
WTA$Player2<-as.factor(WTA$Player2)

#A hiányzó elemek kezelése
WTA$Win1[WTA$Win1 == "N"] <- NA
WTA$Win2[WTA$Win2 == "N"] <- NA

#Hiányzó mérkőzések elhagyása
WTA <- na.omit(WTA)

#Adatok numerikussá alakítás
WTA$Win1 <- as.numeric(WTA$Win1)
WTA$Win2 <- as.numeric(WTA$Win2)

#Bradley-Terry modell építése
WTAModel <- BTm(cbind(Win1, Win2), Player1, Player2, data = WTA)
WTAModel
summary(WTAModel)

#A becsült várhatóértékek es standard hibák
BTabilities(WTAModel)

#Austin a referencia kategória, csak néhányan mutatnak szignifikáns eltérést hozzá képest, érdemes lehet más
#referencia kategóriákat (például a legjobb vagy legrosszabb teniszezőnő) is kipróbálni

#Konfidencia intervallumok a teniszezőnők becsült paramétereire
WTA.qv <- qvcalc(BTabilities(WTAModel))
plot(WTA.qv,levelNames = c("A", "Az", "B", "Ca", "Cl", "D", "E", "Go","G","H","He","Hi","I","J","K","M","Mu","N","O","P","S","S'a","Se","SW","Sh","VW","W"))

#Ha maga a rangsor nem is teljesen egyértelmű, a teniszezőnőket néhány "klaszterbe" tudnánk sorolni

#Valószínűségek számítása: mekkora a valószínűsége, hogy a sorban lévő teniszezőnő legyőzi az oszlopban lévőt
alpha <- exp(BTabilities(WTAModel)[,1])
alpha/outer(alpha, alpha, "+")

#Serena Williams mindenkit elég nagy valószínűséggel győzne le, egyedül Steffi Graf van nagyon közel hozzá
#------------------------------------------------------------------------------------------------------------------------------------
#Élő-pontrendszer példák

#1. példa: NCAA adatok és comperank package
#Egy nagyon egyszerű package a comperank, ami az Élő-pontszámok kiszámítását tartalmazza

#A 2005-ös NCAA amerikai foci liga egy csoportjának adatai
ncaa2005

#Élő-pontszámok változása
rate_elo(ncaa2005)

#Skálázó faktor értéke: ksi = 400
#Eltérés paraméter értéke: K=30

#Rangsor az Élő-pontszámok alapján
rank_elo(ncaa2005)

#Rangsor és Élő-pontszámok változása
rank_elo(ncaa2005, keep_rating = TRUE)

#Megadható egy kezdeti Élő-pontszám érték is
add_elo_ratings(ncaa2005, initial_ratings = 100)
#-------------------------------------------------------------------------------------------------------------------------
#2. példa: AFL adatok és elo package

#A fitzRoy package segítségével rögbi adatokat tudunk betölteni

#Importáljuk a 2023-as szezon eredményeit
afl_raw <- fetch_results_afltables(2023)

#Nézzük meg az adatstruktúrát
str(afl_raw)

#Eredmények hozzáadása (1, ha a hazai csapat nyert, 0.5 döntetlennél és 0, ha a vendég csapat nyert)
afl_23 <- afl_raw %>%
  mutate(Result = ifelse(Home.Points > Away.Points, 1, 
                         ifelse(Home.Points == Away.Points, 0.5, 0)))

#Itt lehetne a szerzett pontok különbségének nagyságát használni (vagy abból valamilyen transzformációval eredményeket meghatározni)


#Élő-pontszámokat meghatározó függvény
elo_score <- function(initial_elos, k, data){
  
  #Élő-pontok meghatározása
  elo <- elo.run(formula = Result ~ Home.Team+ Away.Team,
                 initial_elos = initial_elos,
                 k = k,
                 data = data, history = T) 
  return(elo)
}

#Az összes mérkőzés alapján határozzuk meg az Élő-pontszámokat, ha minden csapat adott pontszámról (1500) indul,
#és K=25 paramétert használunk
afl_elos <- elo_score(1500, 25, afl_23) %>%
  as.data.frame()

#Ellenőrizhető például, hogy az első mérkőzés döntetlennel zárult, így mindkét csapat Élő-pontszáma 1500 marad ezt követően

#A hazai csapat előnyét is beépíthetjük
HFA = 30 #home field advantage

#Élő-pontszámokat meghatározó új függvény
elo_score2 <- function(initial_elos, k, data){
  
  #Élő-pontok meghatározása
  elo <- elo.run(formula = Result ~ adjust(Home.Team, HFA)+ Away.Team,
                 initial_elos = initial_elos,
                 k = k,
                 data = data, history = T) 
  return(elo)
}

#Az összes mérkőzés alapján határozzuk meg az Élő-pontszámokat, ha minden csapat adott pontszámról (1500) indul,
#K=25 paramétert használunk, és 30 ponttal növeljük a hazai csapat Élő-pontszámát
afl_elos2 <- elo_score2(1500, 25, afl_23) %>%
  as.data.frame()

#Ellenőrizhető például, hogy az első mérkőzés döntetlennel zárul, azonban a hazai pálya előnye miatt a vendég csapat
#Élő-pontszáma kicsit nő, míg a hazai csapaté kicsit csökken