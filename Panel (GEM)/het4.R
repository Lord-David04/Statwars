setwd("C:/Users/csiko/Egyetem/5. félév/Panel")

library(plm)
ketto_egyben <- plm(lwage~black+hisp+exper+hours+married+educ+union,
                    data=paneladat,
                    index=c("id", "year"), #kötött sorrend c(i,t)
                    model="within",
                    effect="twoways")
summary(ketto_egyben)
#kiesett az exper --> within transzformáció kinyírja: ez egy mindenkit
#egységesen érintő időhatás

#alternatív megközelítés: időhatásokat idődummykkal is lehet kezelni

#B_union = 0.0775 --> Ez a ceteris paribus (változatlan munkaóra és családi állapot)
#szakszervezeti tagság várható %-os (exp()-1) bérhatása az átlagos egyed ÉS AZ ÁTLAGOS ÉV esetében
exp(7.7582e-02)-1

#2 modelldiagnosztikai teszt

#1) Homoszkedaszticitás --> Breusch-Pagan teszt
library(lmtest)
bptest(ketto_egyben)
#H0: modell az homo
#H1: modell az hetero
#p-érték szinte 0, heteroszkedasztikus a modell

#együttható szignifikanciák --> heteroszked-re robusztus st hibák --> eh. p-érték

#keresztmetszetben: white-féle robusztus st. hibák
#--> amit ezek kezelnek az a keresztmetszeti heteroszkedaszticitás:
#modell hibatag a becsült eredményváltozó (Y_kalap) értékétől függ -->
#ahol nagyobb a becsült Y, ott nagyobb a hiba is

#Panelben: modell hibatagja konzisztensen nagyobb egyes munkások minden évében
#ÉS/VAGY bizonyos éveket minden munkásra nagyobb hibával tud csak becsülni --> heteroszked.

#Korrekció: Arellano-féle robusztus st. hibák kellenek --> korrigál a
#heteroszkedaszticitás panel specifikus eseteire is
coeftest(ketto_egyben,  vcov.=vcovHC(ketto_egyben, method="arellano"))

#2) Autokorreláció a hibatagban van-e?
#--> idioszinkratikus autokorreláció (serial correlation) --> az egyes 'i' egyedek
#különböző 't' időpontjai közötti autokorreláció

#tesztelni --> panel Breusch-Godfrey
#H0: fehérzaj
#H1: van autokorreláció k késleltetésig
pbgtest(ketto_egyben, order=1)
#van elsőrendű autokorreláció
pbgtest(ketto_egyben, order=2)
#itt is van autokorreláció

#autokorreláció --> st. hibákat korrigálni kell rá
#Arellano-féle st. hiba ezt is megoldja
?vcovHC

#--> Nem-é kéne a modellbe berakni y_{t-i}-ket, mint magyarázóváltozó?
#--> Autokorreláció a hibában --> Megoldás: legyen autoregresszió a modellben
#--> Dinamikus panelmodellek

#eddig: Statikus panelmodellek = {pooled_OLS, DiD, within, random, twoways}

#Dinamikus panelmodell:

#y_it=B0+X_it*B+a_i+Gamma*y_i(t-1)+e_it

#ezt a modellt megpróbáljuk illeszteni az adatokra akár within, akár
#random modellekkel, előbújik egy NICKELL-FÉLE TORZÍTÁS:
#Gamma együtthatót konzisztensen alulbecsüljük

#Nézzük meg Monte Carlo (MC) szimulációval
#DGP = Data Generating Process

#y_it=B0+a_i+Gamma*y_i(t-1)+e_it
#e_it~N(0, sigma_e)
#a_i~N(0, sigma_i)
#i-edik egyedhez saját szórás

#a konkrét paraméterek
N <- 100
Times <- 5
#T=5
sigma_e <- 0.25
#kicsi szigma --> nagyobb signal to noise ratio
sigma_i <- 0.5
Gamma <- 0.9

szimulalt_df <- data.frame(i=rep(1:N, times=Times),
                           t=rep(1:Times, each=N),
                           y_it=rep(0,N*Times))

install.packages("data.table")
library(data.table)

szimulalt_dt <- as.data.table(szimulalt_df)

#nézzük meg a 42. megfigyelés y értékét a 3. időszakban
szimulalt_df[szimulalt_df$i==42 & szimulalt_df$t==3,"y_it"]

szimulalt_dt[i==42 & t==3, y_it]
#így egyszerűbb, ez a data table mindent tud, amit a data frame, csak lassabb
#nagy Monte Carlo szimulációknál számít

#új oszlop létrehozása: pl. i+t oszlop
szimulalt_df$uj <- szimulalt_df$i + szimulalt_df$t

szimulalt_dt[, uj:=(i+t)]
szimulalt_dt$uj

#szimuláció
repl_szam <- 200
szimulalt_gammak <- rep(NA, repl_szam)

#y_it = Gamma*y_i(t-1)+a_i+e_it
for (egyed in 1:N) {
  a_i <- rnorm(n=1, mean=0, sd=sigma_i)
  
  for (idoszak in 2:Times) {
    e_it <- rnorm(n=1, mean=0, sd=sigma_e)
    
    szimulalt_dt[i==egyed & t==idoszak,
                 y_it:=(Gamma*szimulalt_dt[i==egyed & t==(idoszak-1),y_it]+
                   a_i+e_it)]
  }
  
}

modell <- plm(y_it~lag(y_it,1), szimulalt_dt,
              index=c("i", "t"), model="within")
summary(modell)
#Gamma kisebb, mint 0,9