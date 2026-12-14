setwd("C:/Users/csiko/Egyetem/5. félév/Idősor2")

#############
### GARCH ###
#############
install.packages("rugarch")
library(rugarch)

# A pénzügyi idősorok volatilitása gyakran nem állandó
# Tapasztalunk magasabb és alacsonyabb volatilitási időszakokat

# Szimuláljunk egy ARCH-folyamatot
SimRes <- ugarchpath( ugarchspec( variance.model = list( model = "sGARCH", garchOrder = c( 1, 0 ) ),
                                  mean.model = list( armaOrder = c( 0, 0 ) ),
                                  fixed.pars = list( mu = 0, omega = 0.01, alpha1 = 0.8 ) ), n.sim = 1000 )
plot( SimRes )
par( mfrow = c( 2, 1 ) )
plot( SimRes, which = 2 )
plot( SimRes, which = 1 )
dev.off()
acf(SimRes@path$residSim)
acf(SimRes@path$residSim^2)
acf(SimRes@path$sigmaSim^2)

# Látszik, hogy szignifikáns autokorreláció van a hozamok négyzete között
# Ezt használjuk fel proxyként a volatilitásra
#max (1,1) késleltetést rakunk a volatilitásra, több késleltetésnél
#nem biztos, hogy stacioner
fit <- ugarchfit( ugarchspec( variance.model = list( model = "sGARCH", garchOrder = c( 1, 0 ) ),
                              mean.model = list( armaOrder = c( 0, 0 ) ) ), SimRes@path$seriesSim )
fit
#ebből sokat lehet kérdezni
#ARCH(1)
#ARFIMA: FI: törtrendben integrált folyamat
#önmagában nem hatásos a Ljung-Box teszt -> súlyozás kell a p,q paraméterek mentén
#nincs autokorreláció a maradékban
#ARCH LM teszt: nincs ARCH hatás
#Nyblom: paraméterek időbeli stabilitását teszteli egyesével
#minden egyes tesztstatisztika elfogadási tartományban van (kritikus értékek)
#együttesen is tesztel, ennek nincs sok értelme
#ha 1-nél nagyobb: csúszóablakos technikák: mi okozza az időbeli változásokat
#rolling window
#vagy időben nem állandó paraméterek
#Sign Bias: előjeltorzítás teszt
#pozitív negatív sokkok hatásai szimmetrikusak vagy aszimmetrikusak
#sima: egyáltalán számít-e az előjel
#szeparáltan negatív és pozitív sokkokra hatás tesztelés
#közös teszt
#általában nem térnek el a hatások: nem lesz jó a sima ARCH-GARCH
#pl.: TGARCH vagy EGARCH kell
plot( fit )
#ezeket ki lehet szedni max átírjuk magyarra a cuccokat
#1: feltételes szórás, két szórásos konf int -> nem állandó a variancia
#2: Value at Risk
#3: feltételes szórás, nagy volatilitás és klasztereződés
#4-6: acf
#7: kereszt korreláció: 0-ban azonos idejű, lagok vannak utána (előre hátra x késleltetésig)
#8: empirikus sűrűségfüggvény a standardizált reziduumokra, ez normális (így szimuláltuk)
#9: qqplot, normális eloszlás
#10: acf standardizált reziduumra, itt van kilógó érték
#11: négyzetesen ugyanez, ha nincs ARCH-hatás, itt sem láthatunk sok kilógót az elején
#12: hírhatás-görbe: sign bias teszthez kapcsolódik, y tengely volatilitás
#különböző értékű késleltetett reziduumokra milyen volatilitásváltozás következik be (ugyanaz)
#ezért szimmetrikus lesz
#jön egy sokk, az az epszilon t-1-ben fog megjelenni

SimRes <- ugarchpath( ugarchspec( variance.model = list( model = "sGARCH", garchOrder = c( 1, 1 ) ),
                                  mean.model = list( armaOrder = c( 1, 0 ) ),
                                  fixed.pars = list( mu = 0, ar1 = 0.3, omega = 0.01, alpha1 = 0.1, beta1 = 0.3 ) ), n.sim = 1000 )

# Vizsgáljuk meg empirikusan a HP árfolyamát
## GARCH
hp <- quantmod::getSymbols( "HPQ", src = "yahoo", from = "1984-02-01", to = "1992-01-01", auto.assign = FALSE )
hp.s <- quantmod::dailyReturn( hp$HPQ.Close )[ -1, ]
plot( hp.s )
plot( hp.s^2 )
acf( hp.s )
acf( hp.s^2 )
acf( abs( hp.s ) )

# Először az idősort kell ARMA modelleznünk

Box.test( hp.s, type = "Ljung", lag=10 )
# Fehérzajnak tekinthető?
#egyre több a paraméter, romlik a hatásosság
lmtest::bgtest(hp.s~1, order=10)

# GARCH modellezhetjük
garch_fit <- ugarchfit( ugarchspec( variance.model = list( model = "sGARCH", garchOrder = c( 1, 1 ) ),
                              mean.model = list( armaOrder = c( 0, 0 ) ) ), hp.s )
garch_fit
#mu: várható érték egyenlet
#omega: varianciaegyenlet
#aplha: ar1 paraméter
#béta: ma1 paraméter
#robusztus standard hibával csak ma rész szignifikáns
#4-es késleltetésnél nem jó a Ljung-Box, de nem lehet ar4 vagy ma4
#nincs ARCH hatás
#időben állandók a tesztstatisztikák
#nincs sign bias (alacsony p-értéke van a negatívnak)
round( coef( garch_fit ), 4 )
plot( garch_fit )
#11: kezeltük az ARCH hatást
#12: szimmetrikus, mert garch11

## EGARCH

egarch_fit <- ugarchfit( ugarchspec( variance.model = list( model = "eGARCH", garchOrder = c( 1, 1 ) ),
                              mean.model = list( armaOrder = c( 0, 0 ) ) ), hp.s )
egarch_fit
#ez még meg tudja becsülni a paramétereket
#több paraméternél ez nehezebb (pl.: DCC-GARCH)
#mert megnő a multikollinearitás
#többváltozós idősormodelleknél is egyre zajosabbak a becslések
#ARCH LM teszt p-értékei megbolondulnak
round( coef( egarch_fit ), 4 )
plot( egarch_fit )
#12: nem szimmetrikus, pontbecslés eltér, konf intek átfednének

## TGARCH
#ennek egyszerűbb az interpretációja

tgarch_fit <- ugarchfit( ugarchspec( variance.model = list( model = "fGARCH", submodel = "TGARCH", garchOrder = c( 1, 1 ) ),
                              mean.model = list( armaOrder = c( 0, 0 ) ) ),
                  hp.s )
tgarch_fit
#éta lesz az új paraméter
#ez jobb specifikáció, mint az EGARCH
#ARCH hatással felmerülnek problémák
round( coef( tgarch_fit ), 4 )
plot( tgarch_fit )
#12: kicsit szögletes


### ARCH-in-mean

mean_fit <- ugarchfit( ugarchspec( variance.model = list( model = "sGARCH", garchOrder = c( 1, 1 ) ),
                              mean.model = list( armaOrder = c( 0, 0 ), archm = TRUE, archpow = 2 ) ), hp.s )
mean_fit
#várható érték egyenlet változik
#volatilitás szórással van mérve
#archm nem szignifikáns robusztus standard hibával
#paramétereknél robusztus st hibát nézünk
round( coef( mean_fit ), 4 )
plot( fitted( mean_fit ) )


cor( )
library( xts )
plotvol <- plot( abs( hp.s ), col = "grey" )
plotvol <- addSeries( sigma( garch_fit ), col = "black", on=1 )
plotvol <- addSeries( sigma( egarch_fit ), col = "red", on=1 )
plotvol <- addSeries( sigma( tgarch_fit ), col = "blue", on=1 )
plotvol <- addSeries( sigma( mean_fit ), col = "green", on=1 )
plotvol


## Skewed Student distribution
# A hozamoknak általában 'fat-talied' eloszlása van
# Erre leginkább a student t eloszlás hasonlít
fit <- ugarchfit( ugarchspec( variance.model = list( model = "sGARCH", garchOrder = c( 1, 1 ) ),
                              mean.model = list( armaOrder = c( 0, 0 ) ) ), distribution.model = "sstd", hp.s )
fit
plot( fit )