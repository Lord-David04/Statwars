setwd("C:/Users/csiko/Documents/Egyetem/3. félév/Öko")

library(readxl)
fat <- read_excel("FAT_Data.xlsx")

#kidobjuk a 0%-os fickót
fat <- fat[fat$Fat>0,]

zsirmodell <- lm(Fat~., data=fat)
summary(zsirmodell)
#jelentős a multikollinearitás a változók között

###Főkomponenselemzés
normalt_adatok <- scale(fat[,2:15])
summary(normalt_adatok)
#minden 0 várható értékű és 1 szórású
#ha növelünk vmit, akkor 1 szórásegységgel változik az eredményváltozó

#kérjük le a kovarianciamátrixot és a korrelációs mátrixot
kovmatrix <- cov(normalt_adatok)
kormatrix <- cor(normalt_adatok)
kovmatrix
kormatrix
#standardizált változókra megyegyezik a kettő

#két kis kezünkkel megcsináljuk a főkomponenseket
sajat <- eigen(kormatrix)
sajatvektor <- sajat$vectors
sajatertek <- sajat$values

#főkomponensek számítása: normált adatok * saját vektorok
#ez a lineáris kombináció
fokomponensek <- normalt_adatok %*% sajatvektor
#14 db változóból lett 14 db főkomponens
#Mi volt a cél?
#A cél, hogy megszüntessük a változók között a korrelációt, ami
#az extrém multikollinearitást okozza
round(cor(fokomponensek),3)
#a lineáris korrelációs együttható minden látens változóra 0
#melyikeket tartsuk meg?
#azokat, amelyekre a variancia nagyobb mint 1
psych::describe(fokomponensek)[,c("mean", "sd")]
#3 főkomponens esetén nagyobb a variancia 1-nél, így ezeket tartjuk meg

sajatertek
#a korrelációs mátrix sajátértékei pont a megőrzött varianciát adják
#számítsuk ki a megőrzött információ hányadot
sum(sajatertek[1:3])/sum(sajatertek)
#80,67% a megőrzött variancia
#ez nagyjából elfogadható
#általánosan 70% fölött ítélik sikeresenek a PCA-t
#mi maradjunk annyiban, hogy inkább legyen 80% fölött
proba <- cbind(fat[,2:15],fokomponensek[,1:3])
#melyik változó melyik főkomponensbe ment?
corrplot::corrplot(cor(proba), method="color")
#az első főkomponens minden elhízással kapcsolatos változót tartalmaz
#elhízás jegyei változóként futtatjuk
#a kor és magasság kerül a kettes és hármas főkomponensbe
#DE! alapból ez a két változó nem is nagyon korrelál a többivel,
#tehát fel sem kellett voln venni a főkomponenselemzésbe
#újra kell csinálni a főkomponenselemzést a kor és a magasság nélkül
#ezek maradnak sima változók

#beépített függvénnyel
gepi_fokomponens <- prcomp(fat[,c(3,5:15)], center=T, scale=T)
#ez magának standardizál
summary(gepi_fokomponens)
#1 főkomponens kell
fat <- cbind(fat, gepi_fokomponens$x[,1])
head(gepi_fokomponens$x)

#nézzük meg a modellt a látens változóval
fokomp_modell <- lm(Fat~Age+Height+gepi_fokomponens$x[,1], data=fat)
summary(fokomp_modell)
#itt minden szignifikáns
#a főkomponens is szignifikáns, hatása: pozitív, mivel az elhízás
#jegyeit hordozza, így ez logikus

#Megoldotta a multikollinearitást?
car::vif(fokomp_modell)
#nincs multikollinearitás a modellben
broom::glance(zsirmodell)
broom::glance(fokomp_modell)
#az ökonometriában mindennek ára van
#megoldottuk a multikollinearitást, közben a főkomponensek létrehozásánál
#az eredeti változók információtartalmának elvesztettük 20%-át
#Mit eredményez ez?
#kisebb magyarázóerőt és rosszabb illeszkedést

#harmadik lehetőség: a korrelációnál húzunk egy 0,8-as értéket
#és amelyik testrész kerülete ez alatt van, azt szintén
#nem vesszük bele a főkomponenselemzésbe
#ez egy arany középút, kapunk egy türhető szintű multikollinearitást
#cserébe nem veszítünk ennyi információt

#Heteroszkedaszticitás vizsgálata a zsirmodellben
#vizuális tesztelés
fat$becsulty <- zsirmodell$fitted.values
fat$hibatag <- zsirmodell$residuals

#szép ábra
library(ggplot2)
ggplot(fat, aes(x=becsulty, y=hibatag))+geom_point()+theme_minimal()
#hááát, szerencsére vannak statisztikai tesztek, hogy eldöntsük
#talán egy kis emelkedést látunk a szórásban az elején

#tesztelünk
install.packages("skedastic")
library(skedastic)

#white teszt
#mivel 14 változónk és 251 megfigyelésünk van, itt kihagyjuk az interakciókat
#squares only verziót használjuk

white_teszt_negyzetes <- white(zsirmodell, interactions = FALSE)
white_teszt_negyzetes$statistic
white_teszt_negyzetes$p.value
#H0: homoszkedasztikus
#p-érték 0,5%, tehát H0-t elvetjük, heteroszkedasztikus a hibatag

#megcsináljuk kézzel
#csinálunk hozzá egy adatbázist
fat$hibanegyzet <- zsirmodell$residuals^2
negyzetek <- fat[,2:15]^2
colnames(negyzetek) <- paste0(colnames(fat[,2:15]),"_negyzet")
white_data <- cbind(fat[,c(2:15,19)],negyzetek)

segedregr <- lm(hibanegyzet~.,data=white_data)
summary(segedregr)
lm_teszt <- 251*summary(segedregr)$r.squared
p_ertek <- 1-pchisq(lm_teszt, 28)
#szabadságfok: megkötések száma

#Robusztus standard hibákkal kezelés
#car package használata
library(car)
library(lmtest)
coeftest(zsirmodell, vcov=hccm(zsirmodell))
#korrigálja a torzított standard hibákat, hogy tudjuk használni
#a következtető statisztikai eszköztárat a modellben
