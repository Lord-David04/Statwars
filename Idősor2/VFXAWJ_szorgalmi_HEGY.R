setwd("C:/Users/csiko/Egyetem/5. félév/Idősor2")

install.packages("uroot")
library(uroot)
?hegy.test

hegy_eredeti <- hegy.test(ap, deterministic=c(1,1,1), lag.method="AIC")
hegy_eredeti
#t_1 p-értéke 0.91, van sima egységgyök az idősorban
#F_2:12 p-értéke 17.23, tehát vannak szezonális egységgyökök is
hegy_stacioner <- hegy.test(ap12diff, deterministic=c(1,0,0), lag.method="AIC")
hegy_stacioner
#t_1 p-értéke 0.0025, nincs sima egységgyök
#F_2:12 p-értéke 0.0395 és
#az egyes frekvenciák p-értékei is <0.05, tehát nincs szezonális egységgyök sem
#stacioner az idősor