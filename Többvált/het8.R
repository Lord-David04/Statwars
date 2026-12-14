setwd("C:/Users/csiko/Egyetem/5. félév/Többvált")

##A gyakorlat során az alábbi csomagokat fogjuk használni:
install.packages("deaR")
library(deaR)
install.packages("Benchmarking")
library(Benchmarking)
install.packages("rDEA")
library(rDEA)
install.packages("Compind")
library(Compind)
install.packages("psych")
library(psych)
#--------------------------------------------------------------------------------------
#Először az rDEA csomagban található "hospitals" adathalmazzal fogunk dolgozni

data(hospitals)

str(hospitals)

help("hospitals", package = "rDEA")

#DEA modelleket több csomagban is implementáltak. Először a Benchmarking csomag dea() függvényét használjuk.
#A függvény nem támogatja a formulákat (sajnos).
#Bár nem feltétlenül szükséges, a jobb áttekinthatőség kedvéért külön objektumokban elmentjük az input- és outputváltozókat.

X <- hospitals[, c("labor", "capital")]
Y <- hospitals[, c("inpatients", "outpatients")]

#A dea() függvény több csomagban is előfordul, a biztonság kedvéért megadjuk melyik csomag függvényét szeretnénk használni:

Benchmarking::dea(X, Y) -> DEA_in_vrs_hosp

DEA_in_vrs_hosp

summary(DEA_in_vrs_hosp)

#Ahogy látjuk, a default opció az inputorientált VRS (Variable Return to Scale, másképp az előadás anygaban szereplő lambda súlyok összege 1) modell

#Kezdetnek jobb lenne egy outputorientált modell:

Benchmarking::dea(X, Y, ORIENTATION="out") -> DEA_out_vrs_hosp

DEA_out_vrs_hosp
summary(DEA_out_vrs_hosp)

#A hatékonyságokat látjuk a képernyőn, de ha szeretnénk velük dolgozni, akkor külön kell kérni őket

DEA_out_vrs_hosp$eff

#Látható, hogy 1-nél nagyobb értékek szerepelnek. Ezek az előadás 31. diáján szereplő LP feladat optimális megoldásait (a diákon \phi-vel jelölt értéket) adják meg.

#Az általunk definiált hatékonysági mutatókat (aminek az értékei 0 és 1 között kell, hogy legyenek) megkaphatjuk, ha a célfüggvényértékek reciprokát vesszük

1/DEA_out_vrs_hosp$eff

hist(1/DEA_out_vrs_hosp$eff)

#Nézzük azokat a kórházakat, ahol a hatékonysági mutató értéke 1:

which(1/DEA_out_vrs_hosp$eff>0.999) -> index_eff_hosp

index_eff_hosp #Az indexek önmagukban sokat nem mondanak

hospitals[index_eff_hosp, ]

#Érdekesebb lenne látni, hol helyezkednek el a síkon ezek a kórházak

plot(hospitals$labor,hospitals$capital)
points(hospitals$labor[index_eff_hosp],hospitals$capital[index_eff_hosp],col="red",pch=16)

plot(hospitals$inpatients,hospitals$outpatients)
points(hospitals$inpatients[index_eff_hosp],hospitals$outpatients[index_eff_hosp],col="red",pch=16)

#Válasszunk ki egy kórházat, ami kevésbé hatékony, legyen például a 786-os címkéjű kórház

1/DEA_out_vrs_hosp$eff[786]
hospitals[786, ]

#Ennek a kórháznak a teljesítménye dominálható másik kórházak lineáris kombinációja segítségével. Kíváncsiak vagyunk, hogyan.
#Szükségünk van a lambda változók értékeire:

DEA_out_vrs_hosp$lambda

#Ez egy kellően nagy méretű mátrix

str(DEA_out_vrs_hosp$lambda)

#Nekünk elegendőek a 786. sorhoz tartózó értékek:

DEA_out_vrs_hosp$lambda[786,]

#Ebből is csak a pozitív értékek a lényegesek

which(DEA_out_vrs_hosp$lambda[786,]>0) -> index_lambda_786

index_lambda_786

DEA_out_vrs_hosp$lambda[786,index_lambda_786] -> lambda_786

#Négy másik kórház értékeivel tudjuk dominálni a 786-os kórház értékeit

hospitals[index_lambda_786,1:4]

#Nézzük a lineáris kombinációt

t(lambda_786) %*% as.matrix(hospitals[index_lambda_786,1:4])

#Ezt kell összehasonlítani a 786-os sorszámú kórház értékeivel:

hospitals[786, 1:4]

#Látható, hogy a lineáris kombináció ugyanannyi kórházi ágyat (capital) és munkaerőt használ,
#de ezekből az értékekből több fekvő- és járóbeteget el tud látni, egészen pontosan 1.834-szor annyit, mint maga a 786 sorszámú kórház

t(lambda_786) %*% as.matrix(hospitals[index_lambda_786,1:4])/hospitals[786, 1:4]

#Ez az 1.834 érték a célfüggvény értéke:

DEA_out_vrs_hosp$eff[786]

#Számoljunk végig egy másik kórházat is, a 778. sorszámút!

which(DEA_out_vrs_hosp$lambda[778,]>0) -> index_lambda_778
DEA_out_vrs_hosp$lambda[778,index_lambda_778] -> lambda_778

t(lambda_778) %*% as.matrix(hospitals[index_lambda_778,1:4])

hospitals[778, 1:4]

#A lineáris kombináció esetén a kórházi ágyak száma megegyezik a 778-as sorszámú kórház kórházi ágyainak számával,
#de a munkaerő tekintetben alatta maradunk 522-481.1142=40.8858 egységgel.
#Ezt a 40.8858 egységet kinyerhetjük a DEA objektumból is, de ahhoz kérnünk kell az úgynevezett slack változók értékét is.

Benchmarking::dea(X, Y, ORIENTATION="out",SLACK=TRUE) -> DEA_out_vrs_hosp

DEA_out_vrs_hosp$sx
DEA_out_vrs_hosp$sx[778,]

#Tehát 383 kórházi ággyal és 522 egységnyi munkaerővel nem tudunk több, mint  1651.419 járóbeteget és 394.8943 fekvőbeteget ellátni,
#de ennyi járó- illetve fekvőbeteget kevesebb munkaerővel is el lehet látni.

t(lambda_778) %*% as.matrix(hospitals[index_lambda_778,1:4])/hospitals[778, 1:4]

#A 778-as sorszámú kórház esetén mind a járóbetegek számát, mind a fekvőbetegek számát 1.134754-szorosára lehet növelni(a rendelkezésre álló inputokból).
#De a járóbetegek számát még tovább lehet emelni 1651.419-1153*1.134754=343.0476 egységgel. Ezt az értéket is tartalmazza a DEA onjektum:

DEA_out_vrs_hosp$sy
DEA_out_vrs_hosp$sy[778,]

#Ezek az sx és sy értékek tulajdonképpen az előadás 33. diáján szereplő LP-ben a delta illetve gamma változók.

#Pareto hatékony pontok esetén ezen válozóknak 0-nak kell lenni. Nézzük meg, hogy azon pontok esetén, amikor a hatékonysági mutató értéke 1, hogy alakulnak ezen értékek

DEA_out_vrs_hosp$sx[index_eff_hosp,]
DEA_out_vrs_hosp$sy[index_eff_hosp,]

#Az összes változó esetén 0-k ezek az értékek a index_eff_hosp halmaz minden pontja Pareto-hatékony pont.

#Vizsgáljuk meg, hogy a nagy vagy kis kórházak a hatékonyabbak. Ehhez kell egy mutató, ami megadja a nagyságot.
#Szerencsére most az első főkomponens alkalmas lesz erre:

principal(hospitals[1:4],nfactor=1,rotate="none")

principal(hospitals[1:4],nfactor=1,rotate="none")$score -> greatness_index

plot(greatness_index,1/DEA_out_vrs_hosp$eff)

#A nagy kórházak hatékonyabbak. Kicsit gyanús is, hogy ennyire egyértelműen jobbak.

#Itt azért egy matematikai összefüggés is állhat a háttérben.
#Azon kórházak, amelyeknél valamelyik outputváltozó értéke maximális, ott a hatékonysági mutató értéke szükségszerűen 1,
#hiszen ezt az értéket a többi érték konvex kombinációjából nem tudjuk kikeverni

#Elérkeztünk a mérethatékonyság kérdéséhez.
#Most, ha van két kórház, akkor nyugodtan összeadhatjuk az input és outputértékeket, az is egy megvalósítható kórház lesz.
#Ha ezt "lefele" is megengedjük, azaz ha egy kórház összes mutatóját megfelezzük, az is egy lehetsége kórház, akkor tulajdonképpen elérkeztünk a konstans mérethozadékos (Constant Return to Scale, CRS) modellhez.
#Konstans mértehozadék esetén a lambda súlyok összegének nem kell 1-nek lennie, csak a súlyok nemnegativitását tételezzük fel, a súlyok összegére nincs korlát.
#Könnyen látható, hogy konstans mérethozadék esetén nem szükségszerű, hogy a maximális kibocsátás esetén az egység hatékonysága szükségszerűen 1 legyen.

#Futassuk újra a modellt kontans mérethozadék feltételezése mellett 

Benchmarking::dea(X, Y, ORIENTATION="out",RTS="crs",SLACK=TRUE) -> DEA_out_crs_hosp

#Ismételjük meg a korábbi elemzéseket

hist(1/DEA_out_crs_hosp$eff)

#Nézzük azokat a kórházakat, ahol a hatékonysági mutató értéke 1:

which(1/DEA_out_crs_hosp$eff>0.999) -> index_eff_hosp

index_eff_hosp

hospitals[index_eff_hosp, ]

#Láthatóan kevesebb kórház esetén lett a hatékonysági mutató értéke 1 

plot(hospitals$labor,hospitals$capital)
points(hospitals$labor[index_eff_hosp],hospitals$capital[index_eff_hosp],col="red",pch=16)

plot(hospitals$inpatients,hospitals$outpatients)
points(hospitals$inpatients[index_eff_hosp],hospitals$outpatients[index_eff_hosp],col="red",pch=16)

#A nagy kórházak közül kevesebb esetében lett a hatékonysági mutató értéke 1.

plot(greatness_index,1/DEA_out_crs_hosp$eff)
abline(lm(1/DEA_out_crs_hosp$eff~greatness_index))

cor(greatness_index,1/DEA_out_crs_hosp$eff)

#Továbbra is pozitív a kapcsolat, de nem annyira "egészségtelen" módon, mint korábban
#A nagyon kicsi kórházak esetén nayobb a változékonyság, és úgy általában is kisebb hatékonyságúak, ami akár hihető is

#Nézzük meg, melyik kórházakat tekinthetjük Pareto-hatékonyoknak:

DEA_out_crs_hosp$sx[index_eff_hosp,]
DEA_out_crs_hosp$sy[index_eff_hosp,]

#Most is minden 1 hatékonyságú kórház "átment a próbán"

#Hasonlítsuk össze a két különböző modellel kapott hatékonysági értékeket:

plot(1/DEA_out_vrs_hosp$eff,1/DEA_out_crs_hosp$eff)

plot(1/DEA_out_vrs_hosp$eff,1/DEA_out_crs_hosp$eff,cex=greatness_index-min(greatness_index)+0.1)

#A pontok nagysága a kórház méretét jelzi. A trend alatti pontok inkább nagyobb méretűek

cor(1/DEA_out_vrs_hosp$eff,1/DEA_out_crs_hosp$eff)

#A Benchmarking csomagban többféle mérethatékonyságot is feltételezhetünk, akár egyedi értékeket is megállapíthatunk, később élünk is majd ezzel
#Most egy olyan modellt nézünk meg, ahol a meglévő "technológiákat" össze tudjuk adni, de nem tudjuk őket nyújtani, csökkenteni.
#Ekkor a lambda változók értéke csak egész értéket vehet fel (0,1,2...). Egy egészértékű modellt kaptunk. Ehhez az RTS argumentumnál az add értéket kell megadnunk.  
#Egészértékű modellek futási ideje jóval nagyobb, mint korábban.


#kezdet <- Sys.time()
#Benchmarking::dea(X, Y, ORIENTATION="out",RTS="add",SLACK=TRUE) -> DEA_out_add_hosp
#vege <- Sys.time()
#eltelt_mp <- as.numeric(difftime(vege, kezdet, units = "secs"))
#cat(sprintf("Eltelt idő: %.3f másodperc\n", eltelt_mp))

#Eltelt idő: 544.935 másodperc - a saját laptopomon futtattam, ami nem egy csúcsmodell

#Térjünk vissza a konstans mérethozadék modelljéhez. Idáig outputorientált modellel dolgoztunk.
#De használhatunk inputorientált modellt is, igazából ez az alapbeállítás.

Benchmarking::dea(X, Y, ORIENTATION="in",RTS="crs",SLACK=TRUE) -> DEA_in_crs_hosp

DEA_in_crs_hosp$eff

hist(DEA_in_crs_hosp$eff)

#Most a hatékonysági értékek legfeljebb az 1 értéket vehetik föl

#Megint hasonlítsuk össze a hatékonysági értékeket input- illetve outputorientált modell estén

plot(DEA_in_crs_hosp$eff,1/DEA_out_crs_hosp$eff)

cor(DEA_in_crs_hosp$eff,1/DEA_out_crs_hosp$eff)

#Ugyanazokat az értékeket kaptuk vissza

#DEA modellt lehet készíteni még a deaR csomag model_basic() függvényével is vagy akár az rDEA csomag dea() függvényével is.
#Az alapmodell tekintetében ezek a függvények lényegében megegyeznek, a szintaktikájuk kicsit más.
#---------------------------------------------------------------------------------------------------------------------------------------



#Nézzünk egy másik problémát. Iskolák adatait elemezzük.

data(PFT1981)

str(PFT1981)

help("PFT1981", package = "deaR")

#Felülírjuk az inputokat és outputokat

X <- PFT1981[, c("Education", "Occupation","Parental","Counseling","Teachers")]
Y <- PFT1981[, c("Reading", "Math","Coopersmith")]

#Most a VRS modell a jobb választás

Benchmarking::dea(X, Y, ORIENTATION="out",RTS="vrs",SLACK=TRUE) -> DEA_out_vrs_school

1/DEA_out_vrs_school$eff

hist(1/DEA_out_vrs_school$eff)

#Több input és több outputváltozónk van, nem meglepő módon arányaiban több iskola esetén lesz a hatékonysági mutató értéke 1,
#és a hatékonysági értékek is magasabbak

which(1/DEA_out_vrs_school$eff>0.999) -> index_eff_school

PFT1981[index_eff_school,]

which(PFT1981$Reading == max(PFT1981$Reading))
which(PFT1981$Math == max(PFT1981$Math))
which(PFT1981$Coopersmith == max(PFT1981$Coopersmith))

which(PFT1981$Education == min(PFT1981$Education))
which(PFT1981$Occupation == min(PFT1981$Occupation))
which(PFT1981$Parental == min(PFT1981$Parental))
which(PFT1981$Counseling == min(PFT1981$Counseling))
which(PFT1981$Teachers == min(PFT1981$Teachers))

#Ezen iskolák mindegyike esetén a hatékonysági mutató értéke 1. Ez nem feltétlenül azért van, mert ezek az iskolák annyira jók vagy hatékonyak,
#hanem azért, mert a többi iskola lineáris kombinációjából nem tudjuk kikeverni a minimumot.
#Bár az iskolák "nyújtása" vagy "zsugorítása" nem reális, egy pici mértékben megengedjük, hogy a fentieken szükségszerűen javítsunk egy kicsit.
#Ilyen egyedi korlátokat a vrs+ érték használatával tudunk megadni. Ekkor a param vektorban megadhatunk 4 értéket.
#Az első az egyedi lambda súlyok minimális értéke, a második a maximális értéke, a harmadik a lambda súlyok összegének minimuma, a negyedik pedig ennek maximuma.
#Ha ilyen egyedi súlyozást állítunk be, érdemes a SLACK változó értékét FALSE-ra állítani, az első LP súlyaira vagyunk kíváncsiak.

Benchmarking::dea(X, Y, ORIENTATION="out",RTS="vrs+",SLACK=FALSE, param = c(0, Inf, 0.9, 1.1)) -> DEA_out_vrsp_school

which(1/DEA_out_vrsp_school$eff>0.999) -> index_eff_school

PFT1981[index_eff_school,]

#Láthatóan kevesebb iskola esetén lett a hatékonyság értéke 1

#Érdemes felhívni a figyelmet a 59-es sorszámú iskolára.
#Ennek az iskolának az outputértékei maximálisak voltak, de most kikerült azon iskolák köréből, ahol a hatékonyság értéke 1.

lambda(DEA_out_vrsp_school)[59,]

#Láthatóan a rövidebb a vektor, mint lennie kellene. Alapból a lambda függvény kihagyja azokat az oszlopokat, ahol mindegyik érték 0
#A mátrixszorzáshoz viszont szükségünk van ezekre az értékekre is, ezt a KEEPREF = TRUE hozzáadásával tudjuk kérni

lambda(DEA_out_vrsp_school,KEEPREF = TRUE)[59,]

#Az 59-es sorszámú iskolát 95%-ban önmagával és 10%-ban egy másik iskola értékével domináljuk. Nyilván ez is megkérdőjelezhető.
#Az lenne a jó, ha bármelyik iskolát csak másik iskola értékeiből állíthatnánk elő. Ezt meg is tudjuk tenni, de újjab argumentumra van szükségünk
#XREF és YREF argumentumban meg tudjuk adnia referencia pontokat; a hatékonysági mutató előállításánál ezket a megfigyeléseket használja. 
#Most az X és Y argumentumban megadott pontok nem szerepelnek a lineáris kombinációban 

X2 <- PFT1981[c(1:58,60:70), c("Education", "Occupation","Parental","Counseling","Teachers")]
Y2 <- PFT1981[c(1:58,60:70), c("Reading", "Math","Coopersmith")]
X59 <- PFT1981[59, c("Education", "Occupation","Parental","Counseling","Teachers")]
Y59 <- PFT1981[59, c("Reading", "Math","Coopersmith")]

Benchmarking::dea(X59,Y59,XREF=X2, YREF=Y2, ORIENTATION="out",RTS="vrs+",SLACK=FALSE,param = c(0, Inf, 0.9, 1.1)) -> DEA_out_vrsp_school2

DEA_out_vrsp_school2

lambda(DEA_out_vrsp_school2)

#Látható, hogy az 59-es iskola outputjait a 44-es iskola értékeinek 1.1-szeresére növelésével tudjuk "dominálni", inkább megközelíteni

PFT1981[59, c("Reading", "Math","Coopersmith")]
PFT1981[44, c("Reading", "Math","Coopersmith")]*1.1
PFT1981[59, c("Education", "Occupation","Parental","Counseling","Teachers")]
PFT1981[44, c("Education", "Occupation","Parental","Counseling","Teachers")]*1.1

#Megjegyezzük, hogy ezzel a módszerrel tetszőleges "fiktív" pontban is meg tudjuk kapni a hatékony felület értékét

#Fogadjuk el a korábbi modell korlátait, és vizsgáljuk meg a Program változó két csoportját:

Benchmarking::dea(X, Y, ORIENTATION="out",RTS="vrs+",SLACK=FALSE, param = c(0, Inf, 0.9, 1.1)) -> DEA_out_vrsp_school #nem szükséges újból lefuttatni, csak didaktikai okokból ismételjük

boxplot(1/DEA_out_vrsp_school$eff~PFT1981$Program)

t.test(1/DEA_out_vrsp_school$eff~PFT1981$Program)

#Egyértelmű különbséget nem tudunk megállapítani, de azért a PFT csoportban kisebbek az értékek. Igazából pont fordítva szeretnénk.
#----------------------------------------------------------------------------------------------------------------------------------


#Végezetül nézzük meg a BoD modellt. Profi kosárlabda (NBA) játékosokat fogunk elemezni
#Az adot elérhetősége: https://bcdanl.github.io/data/nba_players.csv

NBA <- read.csv("nba_players.csv")

str(NBA)

#Sok változó szerepel. Mi az alábbiakat fogjuk használni:
#büntetődobások sikeressége
#kétpontos dobások sikeressége
#hárompontos dobások sikeressége
#1 percre jutó lepattanószerzés
#1 percre jutó asszisztok
#1 percre jutó labdaszerzések száma

NBA$bunteto_arany <- NBA$ft_pct
NBA$ketpontos_arany <- NBA$fg2_pct
NBA$harompontos_arany <- NBA$fg3_pct
NBA$lepattano_per_perc <- NBA$trb / NBA$mp 
NBA$assist_per_perc <- NBA$ast / NBA$mp 
NBA$labdaszerzes_per_perc <- NBA$stl / NBA$mp 

hist(NBA$bunteto_arany)
hist(NBA$ketpontos_arany)
hist(NBA$harompontos_arany)
hist(NBA$lepattano_per_perc)
hist(NBA$assist_per_perc)
hist(NBA$labdaszerzes_per_perc)

NBA2026 <- NBA[which(NBA$season_start_year == 2025),]


NBA2026DEA <- NBA2026[,c(4,5,7,38:43)]
rownames(NBA2026DEA) <- NBA2026$player

NBA2026DEA <- na.omit(NBA2026DEA)

Y_NBA <- NBA2026DEA[,4:9]

#BoD modellhez nincs szükség inputra. De a modell megfeleltethető egy olyan inputorientált CSR modellnek, egyetlen fiktív outputtal,
#aminek az értéke mindig 1

X_NBA <- matrix(1, nrow = nrow(Y_NBA), ncol = 1)

Benchmarking::dea(X_NBA, Y_NBA, RTS = "crs", ORIENTATION = "in", SLACK = FALSE, DUAL = TRUE) -> BoD_NBA

cbind(rownames(Y_NBA),BoD_NBA$eff,NBA2026DEA[,1:3]) -> NBA_eff

NBA_eff[order(BoD_NBA$eff),]

#Nézzük a hatékonysági értékek eloszlását pozíciónként

boxplot(BoD_NBA$eff~NBA2026DEA$pos)

#A centerek láthatóan jobban szerepelnek. Lehet, hogy a kiválasztott teljesítménymutatók lejtenek a centrek felé.

#Érdekes megvizsgálni, hogy a teljesítménymutató hogy változik az életkorral.

plot(NBA2026DEA$age,BoD_NBA$eff)
abline(lm(BoD_NBA$eff~NBA2026DEA$age))

summary(lm(BoD_NBA$eff~NBA2026DEA$age))

cor.test(BoD_NBA$eff,NBA2026DEA$age)

#Az életkor viszonylag keveset magyaráz a hatékonyságból, de legalább szignifikáns pozitív kapcsolatot látunk
#A kor kapcsolatban azt várjuk (legalább is én), hogy fiatalkorban a teljesítmény növekszik a korral, de idősebb korban megfordul
#Másképp: van egy életkor, amikor "top"-on vannak a sprotolók, utána már hanyatlás van. Tehát trendfordulást tételezünk fel
#Nézzük meg, hogy a kvadratikus tag szignifikáns-e

summary(lm(BoD_NBA$eff~NBA2026DEA$age+I(NBA2026DEA$age^2)))

#Konkáv kapcsolatot látunk, de a kvadratikus tag nem szignifikáns
#nincs bizonyíték a trendfordulásra, valószínűleg a "hanyatló" ágon lévő játékosok nincsenek a mintában (vagy nem tökéletes a BoD modellünk) 

#Vizsgáljuk meg a hatékonysági érték és a fizetés közötti kapcsolatot is

plot(NBA2026DEA$salary_usd,BoD_NBA$eff)
abline(lm(BoD_NBA$eff~NBA2026DEA$salary_usd))

summary(lm(BoD_NBA$eff~NBA2026DEA$salary_usd))

cor.test(BoD_NBA$eff,NBA2026DEA$salary_usd)

#Most is szignifikáns pozitív kapcsolatot látunk, de azért azt hittük (legalább is én), hogy szorosabb lesz a kapcsolat

#Tulajdonképpen egy kompozit indexet hoztunk létre. A kompozit index készítésének egyik lehetséges módja a BoD modell.

#Kompozit index készítését segíti a Compind csomag. Ebben van egy ci_bod() függvény.
#Ezen függvény segítségével fiktív input megadása nélkül is tudunk BoD modellt illeszteni.
#Viszont meg kell adni, hogy a kompozit indexben mely változók szerepeljenek. Mi az összes változót szerepeltetni akarjuk.
#Lehetne ez akár default érték is, de sajnos nem az.

ci_bod(Y_NBA,1:6) -> BoD_NBA_ci

BoD_NBA_ci$ci_bod_est

BoD_NBA_ci$ci_bod_weights

#A súlyok most azt jelentik, hogy az outputokat milyen arányokban kombináljuk (ez a kompozit index)

plot(BoD_NBA_ci$ci_bod_est,BoD_NBA$eff)

#Látható, hogy pont ugyanazokat a hatékonysági értékeket (=kompozit index értéke) kaptuk meg