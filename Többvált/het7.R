setwd("C:/Users/csiko/Egyetem/5. félév/Többvált")

##A gyakorlat során az alábbi csomagokat fogjuk használni:
install.packages("quantreg")
library(quantreg)
install.packages("haven")
library(haven)
install.packages("insuranceData")
library(insuranceData)
#--------------------------------------------------------------------------------------
#Elsőként nézzük az úgynevezett Anscombe-féle négyest

data(anscombe)

#Nézzük az y1 eredményváltozó regresszióját x1 magyarázóváltozóval
plot(y1~x1,data=anscombe)
abline(lm(y1~x1,data=anscombe))

summary(lm(y1~x1,data=anscombe))


#Nézzük az y2 eredményváltozó regresszióját x2 magyarázóváltozóval
plot(y2~x2,data=anscombe)
abline(lm(y2~x2,data=anscombe))

summary(lm(y2~x2,data=anscombe))


#Nézzük az y3 eredményváltozó regresszióját x3 magyarázóváltozóval
plot(y3~x3,data=anscombe)
abline(lm(y3~x3,data=anscombe))

summary(lm(y3~x3,data=anscombe))

#Nézzük az y4 eredményváltozó regresszióját x4 magyarázóváltozóval
plot(y4~x4,data=anscombe)
abline(lm(y4~x4,data=anscombe))

summary(lm(y4~x4,data=anscombe))


#Négy nagyon különböző ponthalmazt látunk, de a regressziós output lényegében megegyezik mind a négy esetben.
#Ezen túlmenően is egyeznek az adathalmazok különböző mutatói: átlag, szórás, korrelációs együttható

mean(anscombe$x1)
mean(anscombe$x2)
mean(anscombe$x3)
mean(anscombe$x4)

mean(anscombe$y1)
mean(anscombe$y2)
mean(anscombe$y3)
mean(anscombe$y4)

sd(anscombe$x1)
sd(anscombe$x2)
sd(anscombe$x3)
sd(anscombe$x4)

sd(anscombe$y1)
sd(anscombe$y2)
sd(anscombe$y3)
sd(anscombe$y4)

cor(anscombe$x1,anscombe$y1)
cor(anscombe$x2,anscombe$y2)
cor(anscombe$x3,anscombe$y3)
cor(anscombe$x4,anscombe$y4)

#Ansocmbe üzenete az volt, hogy a regresszió jóságának vizsgálatakor nem elég ezeket a szokásos mutatószámokat nézni,
#ennél mélyebb vizsgálat szükséges, mert csak ezen alapvető mutatók használatakor alapvető különbségeket sem tudunk detektálni az adatokban.

#Illesszünk kvantilis regressziót mind a négy adathalmazra.
#Kvantilis regressziót a "quantreg" csomag rq() függvényével tudunk illeszteni.
#A megfelelő kvantilis értéket a tau paraméterrel tudjuk megadni, ennek default értéke 0,5
#Az rq() függvény nagyon hasonlóan műkodik az lm() függvényhez.
#Részletesebb outputot-ot most is a summary() függvénnyel kaphatunk.
#Summary függvény esetén meg kell adni a hipotézistesztelés módját.
#A default érték 1000 alatti mintára a "rank", ez az előadáson részletesen bemutatott eljárás.
#1000-nél nagyobb mintaelemszám esetén a "nid" a default beállítás.

plot(y1~x1,data=anscombe)
abline(lm(y1~x1,data=anscombe))
abline(rq(y1~x1,data=anscombe),col="orange")

summary(lm(y1~x1,data=anscombe))
summary(rq(y1~x1,data=anscombe))


plot(y2~x2,data=anscombe)
abline(lm(y2~x2,data=anscombe))
abline(rq(y2~x2,data=anscombe),col="orange")

summary(lm(y2~x2,data=anscombe))
summary(rq(y2~x2,data=anscombe))


plot(y3~x3,data=anscombe)
abline(lm(y3~x3,data=anscombe))
abline(rq(y3~x3,data=anscombe),col="orange")

summary(lm(y3~x3,data=anscombe))
summary(rq(y3~x3,data=anscombe))


plot(y4~x4,data=anscombe)
abline(lm(y4~x4,data=anscombe))
abline(rq(y4~x4,data=anscombe),col="orange")

summary(lm(y4~x4,data=anscombe))
summary(rq(y4~x4,data=anscombe))

#Az eredményekből az látszik, hogy az 1., 2. és 4. ponthalmazra az OLS és a LAD módszer nagyon hasonló eredményt ad,
#a 3. ponthalmazra, viszont különbözőt.
#Ha nem csak a becsült együttható értékét nézzük, hanem a hipotézisvizsgálat eredményét is,
#akkor bár a becsült együttható értéke a 4. ponthalmazra nagyon közel van az OLS és a LAD esetben,
#de az x változó az OLS esetén egyértelműen szignifikánsan különbözik 0-tól, LAD regresszió esetén viszont nem.
#Figyeljük meg, hogy néha megjelenik a "Solution may be nonunique" figyelmeztető üzenet.
#Az előadáson bemutattuk, hogy az OLS stabil, a LAD viszont nem.
#De a hibaüzenet csak a lehetőségét engedi meg alternatív megoldásnak, nem állítja ezt biztosan.
#Sajnos lineáris programozás esetén nem egyszerű eldönteni, hogy egyedi megoldással állunk-e szemben vagy sem.

#Az első adathalmazt nézzük meg alaposabban. Mi történik, ha nem csak a medián értékhez tartozó egyenest ábrázoljuk, hanem más kvantiliseket is

plot(y1~x1,data=anscombe)
abline(lm(y1~x1,data=anscombe))
abline(rq(y1~x1,data=anscombe,tau=0.25),col="red")
abline(rq(y1~x1,data=anscombe,tau=0.5),col="pink")
abline(rq(y1~x1,data=anscombe,tau=0.75),col="blue")


summary(rq(y1~x1,data=anscombe,tau=0.25))
summary(rq(y1~x1,data=anscombe,tau=0.5))
summary(rq(y1~x1,data=anscombe,tau=0.75))

#Látható, hogy ezek az egyenesek "közel" párhuzamosak (a párhuzamosságtól való eltérés a kevés adatnak tudható be)
#Ez agy olyan eset, amikor az OLS alkalmazási feltételei teljesülnek, látható, hogy ilyen esetben az OLS és a LAD eredménye nagyon hasonló,
#a különböző kvantilisekhez tartozó szintvonalak (közel) párhuzamosak.

#Nézzük meg a többi ponthalmazt is.


plot(y2~x2,data=anscombe)
abline(lm(y2~x2,data=anscombe))
abline(rq(y2~x2,data=anscombe,tau=0.25),col="red")
abline(rq(y2~x2,data=anscombe,tau=0.5),col="pink")
abline(rq(y2~x2,data=anscombe,tau=0.75),col="blue")


summary(rq(y2~x2,data=anscombe,tau=0.25))
summary(rq(y2~x2,data=anscombe,tau=0.5))
summary(rq(y2~x2,data=anscombe,tau=0.75))

#Az OLS alkalmazási feltételei nem teljesülnek, de az OLS és a LAD regresszió eredményei az előző esethez hasonlóak.
#Árulkódó jel lehet viszont, hogy a harmadik kvartilishez tartozó regressziós egyenes meredeksége nem különbözik szignifikánsan 0-tól.

#Ebben az esetben a kvadratikus tag szerepeltetése a megoldás, mind az OLS, mind a LAD esetben.
summary(lm(y2~x2+I(x2^2),data=anscombe))
summary(rq(y2~x2+I(x2^2),data=anscombe))


#Menjünk tovább a 3. ponthalmazra
plot(y3~x3,data=anscombe)
abline(lm(y3~x3,data=anscombe))
abline(rq(y3~x3,data=anscombe,tau=0.25),col="red")
abline(rq(y3~x3,data=anscombe,tau=0.5),col="pink")
abline(rq(y3~x3,data=anscombe,tau=0.75),col="blue")


summary(rq(y3~x3,data=anscombe,tau=0.25))
summary(rq(y3~x3,data=anscombe,tau=0.5))
summary(rq(y3~x3,data=anscombe,tau=0.75))

#Most mind a három kvartilishez ugyanaz a regressziós egyenes tartozik

plot(y4~x4,data=anscombe)
abline(lm(y4~x4,data=anscombe))
abline(rq(y4~x4,data=anscombe,tau=0.25),col="red")
abline(rq(y4~x4,data=anscombe,tau=0.5),col="pink")
abline(rq(y4~x4,data=anscombe,tau=0.75),col="blue")


summary(rq(y4~x4,data=anscombe,tau=0.25))
summary(rq(y4~x4,data=anscombe,tau=0.5))
summary(rq(y4~x4,data=anscombe,tau=0.75))

#Érezhetően változik a regressziós egyenesekhez tartozó meredekség

#Az lm() függvényhez hasonlóan, most is tudunk előrejelezni a predict() függvénnyel.
#Most csak az 1. ponthalmazon mutatjuk be

predict(rq(y1~x1,data=anscombe,tau=0.25))
predict(rq(y1~x1,data=anscombe,tau=0.5))
predict(rq(y1~x1,data=anscombe,tau=0.75))

#Ha megadunk új adatokat, arra is el tudjuk végezni a becslést 

predict(rq(y1~x1,data=anscombe,tau=0.25),data.frame(x1=1:30))

#Hasonlóképpen működik most is a residuals() függvény

residuals(rq(y1~x1,data=anscombe,tau=0.25))
residuals(rq(y1~x1,data=anscombe,tau=0.5))
residuals(rq(y1~x1,data=anscombe,tau=0.75))

#Figyeljük meg, hogy mindhárom esetben esetben két megfigyelés esetén a reziduális 0.
#Az előadáson láttuk, hogy ez nem véletlenszerű, hanem a kvantilis regresszió esetén szükségszerűség



#--------------------------------------------------------------------------------------------------------------
#Az előző előadáson a munkvállalói adatokat használtuk. Nézzük meg most is ezt az adatbázist
#Most is a jelenlegi fizetést magyarázzuk a kezdőfizetés, a cégnél eltöltött idő, és a korábbi tapasztalat segítségével

Employee <- read_sav("Employee_data.sav")

OLS_employee <- lm(salary~salbegin+jobtime+prevexp, data = Employee)

summary(OLS_employee)

#Nézzük meg ugyanezt LAD regresszió segítségével

LAD_employee <- rq(salary~salbegin+jobtime+prevexp, data = Employee)

summary(LAD_employee)

#Viszonylag hasonló eredményt kaptunk, bár a "prevexp" változó becsült együtthatója valamennyire különbözik.

#Nézzük meg különböző kvantilisekhez tartozó értéket.
#Talán különös érdeklődésra tarthat számot a kezdőfizetés és jelenlegi fizetés közötti kapcsolat

plot(rq(salary~salbegin+jobtime+prevexp, data = Employee,tau=1:99/100))

#Az ábrán a piros vonal a OLS becslés, ami nyilván ugyanaz minden kvantilisre.
#Láthajuk, hogy a kezdőfizetés hatása kisebb a minta "alján", mint a minta tetején.
#Fontos észrevétel, hogy a minta "alja" nem feltétlenül azokat jelenti, akiknek kicsi a kezdőfizetése

#Ha akarjuk, akkor kérhetünk ábrát csak egy paraméterre is. Ezt a par opció használatával tudjuk megtenni.

plot(rq(salary~salbegin+jobtime+prevexp, data = Employee,tau=1:99/100),par=2)

#Sokkal informatívabb az ábra, ha a konfidencia intervallumot is szerepeltetjük rajta.
#Ekkor a summary() függvényre kell alkalmazni a plot() függvényt

plot(summary(rq(salary~salbegin+jobtime+prevexp, data = Employee,tau=1:99/100)),par=2)

#Látható, hogy a regressziós egyenes meredeksége egyértelműen más a minta tetején, mint alján

#Egyrészt hihető, hogy nyílik az olló a kezdőfizetések és a jelenlegi fizetések között, de óhatatlanul felmerül,
#hogy nem heteroszkedasztikus esettel állunk-e szemben.
#A rangsorszám módszer kismintás tulajdonságai jobbak abból a szempontból, hogy nem igényli a hibatag eloszlásának becslését,
#de implicite homoszkedaszticitást feltételez.
#Most elég nagy a mintánk, megpróbálkozhatunk másik hipotézistesztelési eljárással is, ami nem igényli a homoszkadaszticitást
#Ilyen módszer a "nid" és a "boot" is.

plot(summary(rq(salary~salbegin+jobtime+prevexp, data = Employee,tau=1:99/100),se="nid"),par=2)
plot(summary(rq(salary~salbegin+jobtime+prevexp, data = Employee,tau=1:99/100),se="boot"),par=2)

#Kicsit változnak a konfidencia intervallumok, de a végső következtetést ez nem érinti: a minta tetején a kvantilis egyenesek továbbra is meredekebbek, mint a minta alján.



#----------------------------------------------------------------------------------------------------------------------------------------
#Idáig inkább diagnosztikai céllal használtuk a kvantilis regressziót. Nézzünk egy alkalmazást, ahol "saját jogon" használjuk.
#Biztosítási adatokat fogunk elemezni.

data(dataCar)
str(dataCar)

#Az adatbázis gépjármű biztosítások esetén adja meg a szerződő és biztosított jármű néhány adatát, valamint a károk néhány jellemzőjét

#Kezdjük a kárszámok elemzésével

table(dataCar$numclaims)

#Látható, hogy sok esetben nincs kár.
#A kármentes eseteket akár benne is lehetne hagyni a kvantilis regresszióhoz, de tipikus hozzáállás biztosítások esetén,
#hogy a kár valószínűségét, és a kár nagyságát jellemzően két külön modellel becsüljük.
#Mi is ezt követjük, de csak a kár nagyságát fogjuk elemezni

#Válogassuk le azokat az elemeket, ahol volt kár

dataCarY <- dataCar[which(dataCar$numclaims>0),]

#Nézzük meg a károk eloszlását

hist(dataCarY$claimcst0)

#Tipikus káreloszlást láthatunk, sok kis kár, és pár nagyon nagy kár.
#Annyit érdemes megjegyezni, hogy az eredményváltozó eloszlása nem normális.
#Az OLS esetén nekünk a hibatag eloszlására vannak feltevéseink, ami közvetlenül nem megfigyelhető,
#de azért kételkedésre ad okot, hogy tejesül-e ez.
#Másrészt nem csak az átlagos kárnagyságra vagyunk kíváncsiak, hanem a kockázat nagyságára is.
#A kvantilisek segítségével jobb képet kaphatunk a nagy káresetek viselkedéséről.

boxplot(dataCarY$exposure~dataCarY$numclaims)
boxplot(dataCarY$claimcst0~dataCarY$numclaims)

#Látható, hogy ha több káreset fordult elő, akkor nagyobb az exposure értéke, bár az oksági kapcsolat fordított.
#Minél hosszabb ideig van biztosítva valaki annál több kár a valószínű.
#Az exposure érték a mintában 0 és 1 közötti. Gépjárműbiztosításoknál bár elképzelhető a tört éves szerződés, azért az egész év a tipikus.
#Valószínűleg több évig végigkövették a biztosítottak kártörténetét és az aggregált károkat látjuk,
#az exposure értékének 1 értéke pedig egynél hosszabb időintervallumot jelent.
#Az adatok érzékenysége miatt ennél jobban definiált adatok nem nagyon érhetőek el publikusan.

#Nézzük a károk eloszlását a exposure függvényében 

plot(claimcst0~exposure,data=dataCarY)
abline(rq(claimcst0~exposure,data=dataCarY,tau=0.5),col="red")
abline(rq(claimcst0~exposure,data=dataCarY,tau=0.9),col="pink")
abline(rq(claimcst0~exposure,data=dataCarY,tau=0.95),col="blue")
abline(lm(claimcst0~exposure,data=dataCarY))

#Több fontos dolog is látható az ábrán.
#Egyrészt az OLS és a LAD regresszió értéke jelentősen eltér, ami nem is csoda, hiszen pozitív ferdeségű a károk eloszlása
#Az illesztett egyenes meredeksége negatív, ami nagyobb kvantilisek esetén látványosabb
#Aki hosszabb ideje biztosított, ott lehetne a tapasztalattal érvelni.
#De fontos, hogy az az állítás, hogy a tapasztalt vezetők kisebb valószínűséggel okoznak kárt nem állja meg a helyét,
#mert itt a károkozás valószínűsége nem játszik szerepet. A kár nagyságát elemezzük, feltéve, hogy bekövetkezett a kár
#A tapasztalat abból a szempontból sem helytálló érvelés, hogy (vélhetően) az exposure nem a baleset időpontjáig mutatja
#a kockázatban eltöltött időt, hanem az időszak egészére.
#Tehát elképzelhető, hogy valaki a biztosítás megkötése utáni napon okoz kárt, de utána még 10 évig biztosított lesz, károkozás nélkül.
#Valószínűleg valamilyen szelekciós hatás van a háttérben, de jó lenne pontosan látni, hogy milyen.
#Az eredmény abból a szempontból is meglepő, hogy akik hosszabb ideig biztosítottak nagyobb valószínűséggel lesz több káruk,
#így az aggregált kárösszeg is nagyobb lesz.
#A biztonság kedvéért válogassuk le azokat, akiknek pontosan egy káruk van, és nézzük meg ott is a hatást.

dataCarY1 <- dataCar[which(dataCar$numclaims==1),]

plot(claimcst0~exposure,data=dataCarY1)
abline(rq(claimcst0~exposure,data=dataCarY1,tau=0.5),col="red")
abline(rq(claimcst0~exposure,data=dataCarY1,tau=0.9),col="pink")
abline(rq(claimcst0~exposure,data=dataCarY1,tau=0.95),col="blue")
abline(lm(claimcst0~exposure,data=dataCarY1))

#Lényeges változás nem történt

summary(rq(claimcst0~exposure,data=dataCarY1,tau=0.5))
summary(rq(claimcst0~exposure,data=dataCarY1,tau=0.9))
summary(rq(claimcst0~exposure,data=dataCarY1,tau=0.95))

#A hatás szignifikáns, főleg nagy kvantilis érték esetén
#1000-nél több megfigyelésünk van, így a "nid" lesz a default beállítás
#Ha akarjuk, visszatérhetünk a rangsorszám tesztre, ekkora mintára még lefut a módszer

summary(rq(claimcst0~exposure,data=dataCarY1,tau=0.5),se="rank")
summary(rq(claimcst0~exposure,data=dataCarY1,tau=0.9),se="rank")
summary(rq(claimcst0~exposure,data=dataCarY1,tau=0.95),se="rank")

#Térjünk vissza arra az esetre, amikor azok vannak benne a mintában, akiknél van kár. Vizsgáljuk meg a gépjármű értékét.

plot(claimcst0~veh_value,data=dataCarY)
abline(rq(claimcst0~veh_value,data=dataCarY,tau=0.5),col="red")
abline(rq(claimcst0~veh_value,data=dataCarY,tau=0.9),col="pink")
abline(rq(claimcst0~veh_value,data=dataCarY,tau=0.95),col="blue")
abline(lm(claimcst0~veh_value,data=dataCarY))

summary(rq(claimcst0~veh_value,data=dataCarY,tau=0.5))
summary(rq(claimcst0~veh_value,data=dataCarY,tau=0.9))
summary(rq(claimcst0~veh_value,data=dataCarY,tau=0.95))

#A 0.9-es és a 0,5-ös kvantilis értékeknél szignifikáns a gépjármű értéke, és a 0,95-ös értéknél nem

#A 0,5-ös kvantilis értéknél figyelmeztetést kapunk, ez nem nagy gond, de nézzük meg a "boot" beállítású standard hibákat is
summary(rq(claimcst0~veh_value,data=dataCarY,tau=0.5), se = "boot")

#Ekkor nem szignifikáns a gépjármű értéke
#Az eredmény nem tűnik stabilnak

#Nézzük a nem hatását

summary(rq(claimcst0~gender,data=dataCarY,tau=0.5))
summary(rq(claimcst0~gender,data=dataCarY,tau=0.9))
summary(rq(claimcst0~gender,data=dataCarY,tau=0.95))

#Most különsen látszik a kvantilis regreresszió jelentősége.
#A mediánkár nem tér el szignifikánsan férfiak és nők között, de a nagy kvantilisek már igen.
#Férfiak esetén nagyobb a különösen nagy károk valószínűsége.

#Természetesen több változó együttes hatását szeretnénk modellezni.
#Sajnálatos módon, most inkább csak kategória változók vannak.

summary(rq(claimcst0~gender+as.factor(veh_age)+as.factor(agecat),data=dataCarY,tau=0.5))
summary(rq(claimcst0~gender+as.factor(veh_age)+as.factor(agecat),data=dataCarY,tau=0.9))
summary(rq(claimcst0~gender+as.factor(veh_age)+as.factor(agecat),data=dataCarY,tau=0.95))

#Nincs igazán sok szignifikáns változó, bár átkódolás segíthetne,
#a veh_age 1 kategóriát kellene csak szerepeltetni az összes többivel szemben és az agecat esetén is hasonló a helyzet.

#Érdekes megnézni, hogy rangsorszámteszt esetén több szignifikáns hatást láhatunk.
#Vélhetően a heteroszkedaszticitás jelensége okozza az eltérést.

summary(rq(claimcst0~gender+as.factor(veh_age)+as.factor(agecat),data=dataCarY,tau=0.5),se="rank")
summary(rq(claimcst0~gender+as.factor(veh_age)+as.factor(agecat),data=dataCarY,tau=0.9),se="rank")
summary(rq(claimcst0~gender+as.factor(veh_age)+as.factor(agecat),data=dataCarY,tau=0.95),se="rank")

#A modellt tovább lehetne (és kellene) alakítani, de végezetül inkább a biztosítási díjkalulációt akarjuk illusztrálni.
#Természetesen ez most hangsúlyosan illusztráció, ennél alaposabb, mélyebb módszereket használnak a biztosítók,
#de betekintésre azért alkalmas.
#A biztosítás díja legyen a várható kár + 10%*(0.95kvantilis-várható kár).
#A 10% most hasraütésszerű, a pontos érték meghatározása ennél bonyolultabb feladat.
#És figyelembe kellene venni a kárbekövetkezési valószínűséget is.

mean_loss <- predict(lm(claimcst0~gender+as.factor(veh_age)+as.factor(agecat),data=dataCarY))
kvant95loss <- predict(rq(claimcst0~gender+as.factor(veh_age)+as.factor(agecat),data=dataCarY,tau=0.95))

kvant95loss - mean_loss

plot(mean_loss,kvant95loss - mean_loss)
plot(mean_loss,0.1*(kvant95loss - mean_loss))

net_premium = mean_loss + 0.1*(kvant95loss - mean_loss)

net_premium