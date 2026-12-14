setwd("C:/Users/csiko/Egyetem/5. félév/Panel")

paneladatok <- read.csv("wagepan.csv")

#Bootstrap becslések --> konfidencia-intervallum számítás

#Keresztmetszet: "legfrissebb" 1987-es év vizsgálata
adat_egyev <- paneladatok[paneladatok$year==1987,]
#n = 545 munkavállaló

#exper években: átlagra, szórására és mediánjára 95%-os megbízhatóságú
#konfidencia intervallum

#1) Átlag: mintaátlag +- z * sh

minta_atlag <- mean(adat_egyev$exper)
#átlagos munkavállaló kb 10 év tapasztalattal bír a mintában
alfa <- 1-0.95
z <- qnorm(1-alfa/2)
#n = 545 fő: nagy mintaméret --> t(n-1) eloszlás jó közelítése N(0,1)
s <- sd(adat_egyev$exper)
SH <- s/sqrt(nrow(adat_egyev))
#0.07 év: egy konkrét n=545 elemű véletlen minta átlaga várhatóan 0.07 évvel
#tér el a sokasági átlagtól (mintaátlagok átlaga sok mintavételből)

konf_int_atlag <- c(minta_atlag-z*SH, minta_atlag+z*SH)

#2) Szórás: csak akkor alkalmazható, ha a változó, aminek a szórását vizsgálom
#(exper) normális eloszlású!!
hist(adat_egyev$exper) #jobbra nyúlik, mint a fene
#--> konfidencia intervallum formula NEM valid
#de most pénzügyesek leszünk, szóval ez nem érdekel

#Konfidenciaintervallum
szoras_ki_a <- (nrow(adat_egyev)-1)*s^2/qchisq(1-alfa/2, df=nrow(adat_egyev)-1)
szoras_ki_f <- (nrow(adat_egyev)-1)*s^2/qchisq(alfa/2, df=nrow(adat_egyev)-1)
konf_int_szoras <- c(szoras_ki_a, szoras_ki_f)

#ez az intervallum NEM valid: a mintavételek kevesebb, mint 95%-a
#tartalmazza a valós szórást

#3) Medián
median(adat_egyev$exper)
#10 --> 95% konfidencia intervallum = ???

#Bootstrap: a megfigyelt n elemű mintából veszünk nagyon sok (R db)
#szintén n elemű FAE almintát, minden mintából kiszámoljuk a keresett
#stat mutatót ("a statisztikát") --> ezek eloszlását vizsgáljuk --> Konf. Int.

library(boot)

statisztika_szamitas <- function(egesz_minta, kivalasztottak) {
  alminta_atlag <- mean(egesz_minta$exper[kivalasztottak])
  alminta_szoras <- sd(egesz_minta$exper[kivalasztottak])
  alminta_median <- median(egesz_minta$exper[kivalasztottak])
  return(c("átlag"=alminta_atlag, "szórás"=alminta_szoras, "medián"=alminta_median))
}

#játszunk ezzel a függvénnyel
aktualis_kival <- sample(1:nrow(adat_egyev), size=nrow(adat_egyev), replace=TRUE)
statisztika_szamitas(adat_egyev,
                     aktualis_kival)

boot_eredmeny <- boot(adat_egyev, statisztika_szamitas, R=10000)
#ha nagy a futási idő max R=1000-ig le lehet venni, lejjebb semmiképp
boot_eredmeny
str(as.data.frame(boot_eredmeny$t))

hist(boot_eredmeny$t[,1])
#átlag mintavételezési eloszlása --> normális (CHT)
SH_boot  <- sd(boot_eredmeny$t[,1])

hist(boot_eredmeny$t[,2])
#szórás mintavételezési eloszlása --> nem tom mi, de tudom szimulálni

hist(boot_eredmeny$t[,3])
#medián mintavételi eloszlása --> túl kicsi az értékkészlet, így
#nincs nagy szóródása

#95% konfidencia intervallumok --> szimulált mintavételezési eloszlások
#középső 95%-a (2.5 és 97.5 percentilisek)

boot.ci(boot_eredmeny, conf = 0.95, type = "perc", index = 1)
boot.ci(boot_eredmeny, conf = 0.95, type = "perc", index = 2)
boot.ci(boot_eredmeny, conf = 0.95, type = "perc", index = 3)