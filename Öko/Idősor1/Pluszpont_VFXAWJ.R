setwd("C:/Users/csiko/Egyetem/4. félév/Idősor1")

#beolvassuk az Apple részvényárfolyamokat (Yahoo Finance oldalról)
stock <- read.csv("AAPL.csv")
#csak a dátum és close (záró árfolyam) oszlopokat fogom használni
stock <- stock[,c("Date","Close")]
#dátum formátum
stock$Date <- as.Date(stock$Date)
#a 2022-es év adatait fogom használni
stock <- stock[stock$Date>="2022-01-01"&
                 stock$Date<="2022-12-31",]

######Technikai elemzés######
#megnézzük különböző időtávokon az egyszerű mozgóátlagot
#(centrált nem jó technikai elemzéshez, mert nem tudjuk a jövőbeli adatokat előre)
library(zoo)
#10 napos egyszerű mozgóátlag
stock$MA10 <- rollmean(stock$Close,
                       k=10, fill=NA, align="right")
#20 napos egyszerű mozgóátlag
stock$MA20 <- rollmean(stock$Close,
                        k=20, fill=NA, align="right")
#50 napos egyszerű mozgóátlag
stock$MA50 <- rollmean(stock$Close,
                       k=50, fill=NA, align="right")
#vizualizáció
library(ggplot2)
ggplot(stock, aes(x=Date))+
  geom_line(aes(y=Close, color="Apple záróárfolyam"), size=1, col="black")+
  geom_line(aes(y=MA10, color="MA10"), size=1, col="red2")+
  geom_line(aes(y=MA20, color="MA20"), size=1, col="wheat3")+
  geom_line(aes(y=MA50, color="MA50"), size=1, col="dodgerblue3")+
  theme_minimal()
#sima ábraelemzés
#A 2022-es évet tekintve összességében egy csökkenő trend látható
#az Apple záróárfolyamaiban. A 10 és 20 napos mozgóátlagok szorosabban
#követik a valódi árfolyamot, az 50 napos mozgóátlag jobban kiszűri a zajt
#(jobban simít). Továbbá megfigyelhető az ábrán, hogy az mozgóátlag
#paraméterének növekedésével egyre nagyobb a késleltetés is, például
#az 50 napos mozgóátlag esetén 50 nappal később indul a kék vonal.

#összefoglaló és következések
#Az év elején esés figyelhető meg, majd március környékén elkezd ismét emelkedni
#az árfolyam. Itt az árfolyam mindhárom mozgóátlagot áttöri alulról, ami
#alapján a technikai elemzés szerint érdemes részvényt vásárolni.
#Azonban ez nem tartott hosszú ideig, hiszen áprilisban máris egy zuhanás
#indult el és a mozgóátlagokat felülről törte át az árfolyam, tehát ez egy
#eladást jelent. Ezután a 10 és 20 napos mozgóátlagokatnéha érintette alulról
#vagy át is törte az árfolyam, viszont csak rövid időre és a mozgóátlagos
#elemzés alapján júniusig volt érdemes short pozícióban maradni. 
#Júliusban már a kék vonalat is áttörte az árfolyam, ebben az időszakban
#ismét érdemes volt vásárolni, viszont augusztus végén már meg is tört
#ez a lendület és ismét csökkenés indult el mindhárom mozgóátlagot áttörve
#felülről. Év végéig még párszor áttörte az árfolyam a mozgóátlagokat,
#viszont az 50 naposból látszik, hogy itt már egyértelmű csökkenés volt
#megfigyelhető és ezek csak rövid távú ingadozások voltak, tehát eladási
#jelzést adott a technikai elemzés.

#kontextus
#2022-ben elszabadult az infláció, a FED pedig kamatemelésbe kezdett,
#ez okozhatta a csökkenő trendet. 2022 februárjában kitört az orosz-ukrán
#háboró, ennek is lehetett szerepe abban, hogy tavasszal egy hatalmas zuhanást
#figyeltünk meg. Nyáron lazítások történtek a COVID miatti korlátozásokban,
#viszont ősszel ezek visszatértek ismét bizonytalanságot okozva a
#részvénypiacon.