#working directory
getwd()
setwd("S:/BevÖko")

#Adattípusok R-ben
karakter <- "sör"
karakter
typeof(karakter)

logikai <- T
typeof(logikai)

szam <- 5
typeof(szam)
class(szam)

egeszszam <- 7L
typeof(egeszszam)

#double típust át lehet alakítani integer típusra
szam <- as.integer(szam)
typeof(szam)

#az értéknél magasabb tárolási forma a vektor
v1 <- c(12, 5, 9, 78, 3, 27)
#játék
v1[2]
v1[1:4]
v1[c(2, 3, 5)]
v1[-4]
length(v1)
v2 <- v1[3:length(v1)]

v3 <- c(50, "cent")
#a vektor nem alkalmas arra, hogy különböző típusú változókat együtt elmentsünk

#további tárolási módok: mátrix, lista
#legmagasabb és leghasznosabb tárolási mód: dataframe

filmek <- data.frame(Cim=c("Harry Potter", "Gyűrűk Ura", "Halálos iramban", "Keresztapa"),
                     Reszek=c(8, 3, 11, 3), 
                     IMDB=c(5.9, 8.9, 6.8, 9.2),
                     Bevetel=c(7723, 2919, 207, 245),
                     Kategoria=c("Fantasy", "Fantasy", "Akció", "Thriller"))

str(filmek)
#a karaktert érdemes lehet faktorváltozóvá alakítani
#minden legyen faktor, ami minőségi ismérv és ordinális skálán mérjük
#itt ez nominális slála, de később regressziónál nem

filmek$Kategoria <- as.factor(filmek$Kategoria)
str(filmek)

filmek$Reszek
filmek[2, 2:3]

#egy adott film adataira vagyok kíváncsi
#Halálos iramban
filmek[filmek$Cim=="Halálos iramban",]
filmek[3,]

#szeretnénk látni azoknak a filmeknek a címét, amelyek 7-nél
#jobb értékelést kaptak
filmek[filmek$IMDB>7, "Cim"]

#szeretnénk látni azoknak a filmeknek a címét, amelyek 7-nél
#jobb értékelést kaptak és legalább 1 milliárd dollár
#bevételt értek el
filmek[filmek$IMDB>7&filmek$Bevetel>=1000, 1]

#szeretnénk látni azoknak a filmeket, amelyek fantasy kategóriába tartoznak
#vagy legalább 5 rész készült belőlük
filmek[filmek$Kategoria=="Fantasy"|filmek$Reszek>=5,1]

#számítsuk ki a legalább 6-os értékelést kapott filmek átlagos bevételét
mean(filmek[filmek$IMDB>=6,"Bevetel"])

#package telepítése
install.packages("ISLR")
library(ISLR)

#Auto adatbázis
fix(Auto)

#Adatstruktúra, változók átalakítása
str(Auto)
Auto$origin <- as.factor(Auto$origin)
str(Auto)

#a helpben adatbázis leírását megnézni
#3 logikai feltétel vagy szűrés
Auto[Auto$weight>=3000,"name"]
Auto[Auto$acceleration<=10|Auto$year==71, "name"]
Auto[Auto$origin==2&Auto$mpg==2, "name"]

#summary függvényt kérjünk le numerikus változókra
summary(Auto$mpg)
summary(Auto$cylinders)
summary(Auto$displacement)
summary(Auto$horsepower)
summary(Auto$weight)
summary(Auto$acceleration)

summary(Auto[,1:6])
boxplot(Auto$horsepower)
#outliereket jelöl a boxplot
#Q1-1,5*IQT
#Q3+1,5*IQT
boxplot(Auto$acceleration)

#részletesebb leíró statisztika
install.packages("psych")
psych::describe(Auto[,1:6])
#trimmed: nyesett átlag
#mad: minimum absolute deviation
#skew: ferdeség (alfa3)
#kurtosis: csúcsosság (alfa4)
#se: standard hiba

#szeretnénk lekérni summary függvényt az origin változó szerint
by(Auto[,1:6], Auto$origin, summary)

#egy függvényt több változóra akarunk alkalmazni
lapply(Auto[,1:6], mean)

#mi van akkor, ha alapból listát ad a függvény?
quantile(Auto$horsepower)
lapply(Auto[,1:6], quantile)
sapply(Auto[,1:6], quantile)
