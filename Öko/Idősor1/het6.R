setwd("C:/Users/csiko/Egyetem/4. félév/Idősor1")

#Simító és szűrő eljárások
#Német GDP adatok
library(readxl)
Germany <- read_excel("GDP_Germany.xlsx")
library(zoo)
#egyszerű mozgóátlag - 4 tagú
#itt a tagszám meghatározására nincs praktika, mert ez
#éves adat
#negyedéves - 4 tagú
#havi - 12 tagú
#szezonalitás miatt az éven belüli adatoknál a periódusok
#számát érdemes használni, hogy teljes évet fedjünk le a számolásnál
Germany$MA4 <- rollmean(Germany$gdp_per_capita,
                        k=4, fill=NA, align="right")
#4 tagú, hogy szezonalitás ne játszon szerepet (I-H gyanús)
#hátra tekint: jobbra van igazítva (historikus adatokból számol)

#Folytatjuk a legutóbbit
#centrált mozgóátlag
#figyelembe veszi a t időpont előtti és utáni megfigyeléseket is
#az idősor eleje és vége is rövidülni fog
Germany$CMA4 <- rollmean(Germany$gdp_per_capita,
                         k=4, fill=NA)
#otthoni gyakorlásként ki lehet számolni kézzel

#Exponenciális mozgóátlag
install.packages("pracma")
library(pracma)

Germany$EMA <- movavg(Germany$gdp_per_capita, n=9, type="e")
?movavg
#e az exponenciális
#az alfa=2/(n+1)
#általánosan alfa=0,2-t használunk, akkor n=9
#ha alfa=0,2 értéket szeretnénk, akkor n mennyi legyen
#s a sima mozgóátlag (így is lehet használni)

#nézzük meg, hogy melyik simított a legszebben
library(ggplot2)
ggplot(Germany, aes(x=year))+
  geom_line(aes(y=gdp_per_capita, color="Német GDP"), size=1, col="green4")+
  geom_line(aes(y=MA4, color="MA4"), size=1, col="red")+
  geom_line(aes(y=CMA4, color="CMA4"), size=1, col="wheat")+
  geom_line(aes(y=EMA, color="EMA"), size=1, col="dodgerblue3")+
  theme_minimal()
#exponenciális alatta van nagyon
#egyszerű mozgóátlag nem annyira rossz, késleltetve követi le
#centrált mozgóátlag szépen leköveti és kisimítja
#pénzügyekben gyakran használják a mozgóátlagokat
#ez a technikai elemzés
#5-10-20-50-100-200 napos mozgóátlagokat illesztenek az idősorra (árfolyam)
#azt vizsgálják, hogy lefelé vagy felfelé áttöri-e az idősor
#ezeket a technikai szinteket, ha igen akkor feltehetően tartós
#csökkenésre vagy növekedésre lehet számítani

#H_P szűrő
#negyedéves adatok 1600
#éves adatok 100
#havi adatok 14400
#wikipédia
#leggyakrabban arra használjuk, hogy kiszűrjük az idősorból a cikluskomponenst
install.packages("mFilter")
library(mFilter)
HP_Germany <- hpfilter(Germany$gdp_per_capita, freq=100, type="lambda")
HP_Germany$cycle #ki lehet menteni külön a ciklus komponenst
Germany$cycle <- HP_Germany$cycle

#hogy alakult a német egy főre jutó gdp ciklus komponense
ggplot(Germany, aes(x=year))+
  geom_line(aes(y=cycle), col="red")+
  theme_minimal()
#70-es évek elején csökkenés (olajválság)
#kérész életű fellángolás, majd súlyos visszaesés (keleti blokk vége)
#egyesítés után fellendülés
#90-es évek végén megugrott a munkanélküliség, óriási recesszió, dotkomválság

#####Sztochasztikus idősorok############
#generálunk egy fehérzaj folyamatot
set.seed(154)
WN <- rnorm(500, mean=7, sd=2)
plot.ts(WN)
abline(h=7, col="dodgerblue3", lty="dashed", lwd=2)
#igen, időfüggetlennek tűnik a várható érték, nem marad tartósan a 7-es várható
#érték alatt vagy felett, körülötte ingadozik
#nagyjából egy állandó sávban szóródnak a megfigyelések, nem nő
#vagy csökken a szórás az idő előrehaladtával
#gyengén stacionernek tűnik az idősor, mert időfüggetlen a várható érték
#és a varianciája

#fehérzaj-e?
#nincs autokorreláció a különböző késleltetések között
#Teszteket kell erre alkalmazni:
#Durbin-Watson
#Ljung-Box teszt
#Breusch-Godfrey teszt

#minden fehérzaj folyamat stacioner, de nem minden stacioner folyamat fehérzaj
install.packages("lmtest")
library(lmtest)
#k késleltetésre használható a BG teszt
#H0: k késleltetésig nincs autokorreláció (fehérzaj)
bgtest(WN~1, order=10)
#10 késleltetésig nézi
#p érték 38%, tehát 10 késleltetésig nincs autokorreláció
#fehérzajnak tekinthető a folyamat