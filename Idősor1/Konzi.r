setwd("C:/Users/csiko/Egyetem/4. félév/Idősor1")
#Székács Márk szellemi terméke az alapja a megoldásnak

library(readxl)
bus<-read_excel("bus.xlsx")

library(ggplot2)
ggplot(data=bus, aes(x=bus$Date, y=bus$Bus))+geom_line()

bus$t<-1:nrow(bus)

#a) feladat
bus$Szakasz<-"1.szakasz"
bus$Szakasz[bus$Date>"2001-10-01"&
              bus$Date<="2009-10-01"]<-"2.szakasz"
bus$Szakasz[bus$Date>"2009-10-01"]<-"3.szakasz"

bus$Szakasz<-as.factor(bus$Szakasz)


#b)feladat
bus$Quarter<-quarters(bus$Date)
bus$Quarter<-as.factor(bus$Quarter)

#kontrasztok létrehozása
contrasts(bus$Quarter)
contr.sum(4)
KontrasztMatrix<-contr.sum(4)
rownames(KontrasztMatrix)<-rownames(contrasts(bus$Quarter))
colnames(KontrasztMatrix)<-c("Q1","Q2","Q3")

KontrasztMatrix
contrasts(bus$Quarter)<-KontrasztMatrix


modell1<-lm(data=bus, Bus~t+Szakasz+t*Szakasz+Quarter)
summary(modell1)
#minden szignifikáns  

#c)
#A paraméterek azt mutatják meg, hogy az adott negyedévben átlagosan hány millió
# fővel utaztak többen vagy kevesebben a főátlaghoz (trendhez) képest.
-sum(modell1$coefficients[5:7])

#d)
modell1$coefficients["t"]
modell1$coefficients["t"] + modell1$coefficients["t:Szakasz2.szakasz"]
modell1$coefficients["t"] + modell1$coefficients["t:Szakasz3.szakasz"]
# nem kérdés a feladatban de ha ilyen kellene: A 3. szakaszban (2010. első negyedévétől kezdve)
# negyedévente átlagosan 0,274 millió fővel  nőtt a buszon utazók száma a trend szerint,
#a többi hatás (pl. szezonalitás) változatlansága mellett.



#e) feladat
#főátlag: 
B0 <- modell1$coefficients[1]
B0
#csoporthatás:
modell1$coefficients[5]
modell1$coefficients[6]
modell1$coefficients[7]
sum(modell1$coefficients[5:7])
#csoportátlagokhoz kell a tengelymetszet, az adott szakasz együtthatója(elsőnél ez 
#benne van a referenciában) és a csoporthatások is amit most számoltunk 


#f) feladat
bus$Hibatag<-modell1$residuals
bus$Hibatag_Lag1<-c(NA,bus$Hibatag[1:(length(bus$Hibatag)-1)])
cor(bus[2:nrow(bus),c("Hibatag","Hibatag_Lag1")])
#közepes mértékű elsőrendű autokorreláció van
#egyszerűbben:
acf(bus$Hibatag, plot=FALSE)    #lag.max-al még lehet korlátozni mennyit írjon ki

####Mozgoátlagos#####
library(forecast)
trend<-ma(bus$Bus, order=4)#mert 4-ed éves adatokkal dolgozunk
trend<-as.numeric(trend)
plot(trend)

#b) 
bus$TrendSzurt<-bus$Bus-trend

szezonhatas<-by(bus$TrendSzurt[3:76], bus$Quarter[3:76],mean)
szezonhatas
mean(szezonhatas)

#korrigált szezonindex:
szezonhatas$KorrSzezIndex<-szezonhatas-mean(szezonhatas)
mean(szezonhatas$KorrSzezIndex)
szezonhatas$KorrSzezIndex
#A korrigált szezonindexek azt mutatják meg, hogy az adott negyedévben átlagosan
#hány millió utassal volt magasabb/alacsonyabb a forgalom a mozgóátlaggal simított trendnél.
#(multiplikatívnál az értelmezésben hányad van!)


#c)
bus$SzezKiig <- bus$Bus - szezonhatas$KorrSzezIndex[bus$Quarter]
#trend és zaj/hibatag/reziduum/véletlen komponenseket
library(ggplot2)
ggplot(data = bus, aes(x = Date)) +
  geom_line(aes(y = Bus, color = "Eredeti idősor"), size = 1) +
  geom_line(aes(y = SzezKiig, color = "Szezonálisan kiigazított"), size = 1.2) +
  labs(title = "Eredeti és szezonálisan kiigazított buszutazási idősor",
       y = "Utasok száma (millió fő)", 
       x = "Dátum",
       color = "Idősor típusa") +
  theme_minimal()


#d) feladat
bus$Reziduum <- bus$TrendSzurt - szezonhatas$KorrSzezIndex[bus$Quarter]
plot(bus$Reziduum,type="line")
#kinézetre gyengén stacioner, azaz várható értéke és szórása állandó
acf(bus$Reziduum[3:76])
#gyenge másodrendű autokorreláció van -> nem fehérzaj, nem használható előrejelzésre
