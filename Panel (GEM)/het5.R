setwd("C:/Users/csiko/Egyetem/5. félév/Panel")

N <- 100
Times <- 5
sigma_e <- 0.25
sigma_i <- 0.5
Gamma <- 0.9

szimulalt_df <- data.frame(i=rep(1:N, times=Times),
                           t=rep(1:Times, each=N),
                           y_it=rep(0,N*Times))
library(data.table)
szimulalt_dt <- as.data.table(szimulalt_df)
szimulalt_dt[i==42 & t==3, y_it]

szimulalt_df$uj <- szimulalt_df$i + szimulalt_df$t

szimulalt_dt[, uj:=(i+t)]

repl_szam <- 200
#1000 alá nem illik menni egy jó szimulációnál, ez csak szemléltetés
szimulalt_gammak <- rep(NA, repl_szam)

#szimuláció
for (egyed in 1:N) {
  a_i <- rnorm(n=1, mean=0, sd=sigma_i)
  
  for (idoszak in 2:Times) {
    e_it <- rnorm(n=1, mean=0, sd=sigma_e)
    
    szimulalt_dt[i==egyed & t==idoszak,
                 y_it:=(Gamma*szimulalt_dt[i==egyed & t==(idoszak-1),y_it]+
                          a_i+e_it)]
  }
  
}

library(plm)
modell <- plm(y_it~lag(y_it,1), szimulalt_dt,
              index=c("i", "t"), model="within")
summary(modell)
#0.9 alatti, nincs véletlen mag

#új anyag
#200 ismétlés

for (replikacio in 1:repl_szam) {
  
  #Tabula rasa: tiszta lap
  szimulalt_df <- data.frame(i=rep(1:N, times=Times),
                             t=rep(1:Times, each=N),
                             y_it=rep(0,N*Times))
  szimulalt_dt <- as.data.table(szimulalt_df)
  
  for (egyed in 1:N) {
    a_i <- rnorm(n=1, mean=0, sd=sigma_i)
    
    for (idoszak in 2:Times) {
      e_it <- rnorm(n=1, mean=0, sd=sigma_e)
      
      szimulalt_dt[i==egyed & t==idoszak,
                   y_it:=(Gamma*szimulalt_dt[i==egyed & t==(idoszak-1),y_it]+
                            a_i+e_it)]
    }
    
  }
  
  library(plm)
  modell <- plm(y_it~lag(y_it,1), szimulalt_dt,
                index=c("i", "t"), model="within")
  szimulalt_gammak[replikacio] <- modell$coefficients[1]
  
  print(paste("Itt tartunk:",replikacio,"/",repl_szam))
  #paste0: szóközök nélkül fűz össze
  #paste: szóközökkel fűz össze
}

#replicate függvény replikálásra, saját függvényt ezen belül végig lehet
#küldeni, ez gyorsabb lenne
#plply = "parallel lapply" párhuzamosítva alkalmazza a lapply-t

hist(szimulalt_gammak)
#0.9 az eloszlás szélén van
#konzisztens lefelé torzítás (Nickell-féle torzítás)
#endogenitás jelenik meg a modellben
#random hatás nem szüntetné meg a problémát, csak lambda-szorosára csökkentené

#Nickell-féle torzítás a dinamikus panel strukturális endogenitásából ered
#Megoldás: instrumentális változók (IV) alkalmazása

#Szimulált példa: 3 változót, adott korrelációmátrixszal

korrel_matrix <- matrix(c(1, 0.6, 0.8,
                          0.6, 1, 0,
                          0.8, 0, 1),3,3)
korrel_matrix

install.packages("mgcv")
library(mgcv)

#többváltozós normális eloszlásból generálunk
#ebből a csomagból többváltozós t-eloszlást is tudunk generálni

set.seed(23)

adatok <- mgcv::rmvn(n=1000,
                     mu=c(0,0,0),
                     V=korrel_matrix)
#kovarianciamátrixot vár, de korrelációmátrixot adok neki
#adatok standardizáltak lesznek

adatok <- as.data.frame(adatok)

cor(adatok)

colnames(adatok) <- c("x", "h", "z")
cor(adatok)

adatok$y <- 1*adatok$x + 1*adatok$h + rnorm(n=1000, mean=0, sd=0.3)

#y: eredményváltozó - dolgozók bére
#x: megfigyelt magyarázóváltozó - oktatásban töltött évek száma
#h: nem megfigyelt magyarázóváltozó (hidden variable) - egyéni szorgalom

#illesztett regressziós modell: y=B*x + e --> e-ben ott van a h hatása
#--> cor(x,e) <> 0 --> endogenitás --> B együttható torzított lesz:
#felveszi a 'h' hatását is

sima_ols <- lm(y~x, data=adatok)
summary(sima_ols)
#becsült B=1.59=1*x+cor(x,h)*1*h

#Reálisabban becsüljük meg a B együtthatót --> z: instrumentum (IV)

#z egy jó instrumentum, ha:
#1. korrelál az x-szel = erős instrumentum
#2. nem korrelál h-val
#3. y-ra csak x-en keresztül hathat

#először csinálunk egy regressziót, ahol IV-vel magyarázzuk x-et
#x kalapot megkapjuk és ezt tesszük bele a regresszióba, amivel Y-ont prediktáljuk

#kétlépcsős legkisebb négyzetek módszere (2SLS: 2-Stage Least Squares)
#csak az 1. feltételt tudjuk ellenőrizni, a többit nem

#Stage 1.
adatok$x_hat <- predict(lm(x~z, data=adatok))

#Stage 2.
summary(lm(y~x_hat, data=adatok))

#becsült B = 0.93 +- (0.07*1.96) --> 95% KI tartalmazza az 1-et
#ez inkább magyarázó modell, mint előrejelző modell