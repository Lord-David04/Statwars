#alapértelmezett mappa beállítása
setwd("S:/BevÖko")

#xlsx fájlt importálunk
install.packages("readxl")
library(readxl)

haz <- read_excel("Practice.xlsx")
str(haz)
haz$Condition <- as.factor(haz$Condition)
unique(haz$Condition)
unique(haz$Rooms)

#leíró statisztika
summary(haz)
#Ár vizsgálata
#maximum nagyon messze van a felső kvartilistól
#balra ferde, jobbra elnyúló (medián kisebb az átlagnál)
#alátámasztja a medián és átlag egymáshoz viszonyított pozíciója
#illetve a kvartilisekből is erre következtetünk
boxplot(haz$Price)
plot(haz$Size, haz$Price)
haz <- haz[haz$Price<100000,]

#részletesebb leíró stat
install.packages("psych")
psych::describe(haz$Price)
#jobbra elnyúló az eloszlás
#csúcsosabb a vele azonos szórású normális eloszláshoz képest
install.packages("moments")
moments::skewness(haz$Price)
moments::kurtosis(haz$Price)
#itt nem vonják le a 3-at az alfa 4 esetén
#így ezt 3-hoz mérjük

#kereszttábla
table(haz$Town,haz$Condition)
#teljes tblázatra számított megoszlás
prop.table(table(haz$Town,haz$Condition))
round(prop.table(table(haz$Town,haz$Condition)), 3)
#házi dolgozatban is 2-3 tizedesjegyre kerekítés

#írunk egy függvényt a gyakorisági sorokra
gyakorisagi_sor <- function(x){
  Table <- data.frame(table(x))
  Table$kumgyak <- cumsum(Table$Freq)
  Table$relgyak <- round(prop.table(Table$Freq),2)
  Table$kumrelgyak <- cumsum(Table$relgyak)
  Table
}
gyakorisagi_sor(haz$Condition)

##Becsléselmélet
#konfidencia intervallum becslése FAE mintából
#becsüljük meg az ár konfidencia intervallumát 
#95%-os megbízhatósági szint mellett
#1-alfa -> megbízhatósági szint
#alfa -> szignifikanciaszint
#t-szorzó
atlag <- mean(haz$Price)
alfa <- 0.05
t <- qt(1-alfa/2, 148-1)
se <- sd(haz$Price)/sqrt(nrow(haz))
also <- atlag-t*se
felso <- atlag+t*se
c(also, felso)

#beépített fügvénnyel
install.packages("Hmisc")
Hmisc::smean.cl.normal(haz$Price)

####Hipotézisvizsgálat####
#lépései
#1. lépés: felírjuk a hipotéziseket
#H0 - nullhipotézis, valamilyen formában egyenlőséget kell tartalmaznia
#H1 - alternatív hipotézis, ellentmond a nullhipotézisnek
#Ha H0: <= vagy >=, akkor ezt összetett hipotézisnek nevezzük
#ilyenkor szükség van egy technikai H0-ra, ahol = szerepel
#ebben az egy pontban fogjuk ismerni a próbafüggvény eloszlását

#Honnan tudjuk, hogy hány oldali próbával van dolgunk?
#lehet egyoldali (bal vagy jobb), vagy kétoldali a próba
#H1-ből tudjuk, ha ott != (nem egyenlő) szerepel,
#akkor kétoldali
#ha < szerepel, akkor baloldali, ha > szerepel, akkor jobboldali a próba
#p érték alapján jól kell dönteni, különben 0 pont!!!

#egymintás hipotézisvizsgálat várható értékre
#Állítás: kínálatban szereplő ingatlanok várható területe 130 nm
#mu = 130
#H0: mu=130
#H1: mu!=130
#ez egy kétoldali próba
atlag <- mean(haz$Size)
se <- sd(haz$Size)/sqrt(148)
t_proba <- (atlag-130)/se
#kritikus értékek - alfa=0.05
c(qt(0.025, 147), qt(0.975, 147))
#a próbafüggvény értéke (-0.607) az elfogadási tartomány
#része, tehát H0-t nem tudjuk elvetni
#ingatlanok várható területe nem különbözik szignifikánsan 130 nm-től
#gyenge vagy puha döntés: ha nem tudjuk elvetni
#első-, másodfajú hiba

#p-érték számítása
p_value <- pt(t_proba, 147)*2
#p<alfa, H0-t elvetjük
#p>alfa, H0-t nem tudjuk elvetni

t_teszt <- t.test(haz$Size, alternative = "two.sided", mu=130)
t_teszt

#alternative baloldali esetén "less", jobboldali
#esetén "greater"

#Kétmintás várható érték próba
#Kétmintás t-próba
haz$excellent <- ifelse(haz$Condition == "excellent", 1, 0)
#a varianciák egyezősége nem teljesül, ilyenkor a welch-féle
#t-próbát kell alkalmazni
#Állítás: a kitűnő állapotú ingatlanok drágábbak
#mu(nem kitűnő)-mu(kitűnő)<0
#H1: mu(nem kitűnő)-mu(kitűnő)<0 (baloldali)
#H0: mu(nem kitűnő)-mu(kitűnő)>=0
#H0T: mu(nem kitűnő)-mu(kitűnő)=0
ketmintas <- t.test(haz$Price~haz$excellent, data=haz,
                    var.equal=F, alternative="less")
ketmintas
#p-értékszinte 0, minden szokásos szignifikanciaszint mellett
#H0-t és H0T-t elvetjük, tehát kitűnő állapotú ingatlanok
#várható ára szignifikánsan magasabb

#Nagymintás nem paraméteres próbák
#illeszkedésvizsgálat - normalitás tesztelése
#Normális eloszlást követ-e az ár?
#H0: normális eloszlás
#H1: nem normális eloszlás
#Shapiro-Wilk, Jarque-Berra, Kolmogorov-Smirnov, Doornik-Hansen, stb.
shapiro.test(haz$Price)
?shapiro.test
#p-érték szinte 0, tehát H0-t elvetjük, nem követ
#normális eloszlást az ár

#asszociáció
#kettő kategória változó közötti kapcsolatot vizsgáljuk
#H0: nincs kapcsolat
#H1: van kapcsolat
#kereszttáblán alapszik a vizsgálat
install.packages("gmodels")
library(gmodels)
CrossTable(haz$Town, haz$Condition,
           chisq = T, sresid = T,
           fisher = T, format = "SPSS")
#df_ (r-1)*(c-1)
#p-érték szinte 0, H0-t elvetjük,
#szignifikáns kapcsolatot feltételezünk a két változó között
#Cramer mutatót ki lehetne számolni
#feltétel, hogy a függetlenség feltételezése melletti
#gyakoriságok minden cellában legalább 5-ös értéket vesznek fel

#Varianciaanalízis (ANOvA)
#egy minőségi és egy mennyiségi változó kapcsolata
anova <- aov(Price~Condition, data=haz)
summary(anova)
#SST=SSK+SSB
summary(anova)
#F próba
#kizárólag jobboldali próba
#H0: nincs kapcsolat
#p-érték szinte 0, H0-t elvetjük, van kapcsolat
#az ingatlan állapota és ára között