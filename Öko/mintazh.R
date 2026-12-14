setwd("C:/Users/csiko/Documents/Egyetem/3. félév/Öko")

install.packages("readxl")
library(readxl)
hkf <- read_excel("Zoli-adatbázis.xlsx")

#átalakítás
hkf$BpNvTvKo <- as.factor(hkf$BpNvTvKo)
hkf$HFneme <- as.factor(hkf$HFneme)
hkf$Kert <- as.f

hkf$HFneme <- relevel(hkf$HFneme, ref="0")
hkf$Kert <- relevel(hkf$Kert, ref="0")
modell1 <- lm(ElelmEFt~BpNvTvKo+TLetszam+Kert+GepKocsi+VendlEtk+HFneme+
                HFkora+JovEFt, data=hkf)
summary(modell1)

confint(modell1)

modell2 <- lm(ElelmEFt~BpNvTvKo+TLetszam+Kert+GepKocsi+VendlEtk+HFneme+
                HFkora+JovEFt+I(JovEFt^2)+I(HFkora^2)+VendlEtk*JovEFt+
                VendlEtk*TLetszam, data=hkf)
summary(modell2)

#c
broom::glance(modell1)
broom::glance(modell2)

#d
lmtest::waldtest(modell1, modell2, test="Chisq")
#H0-t elvetjük minden szokásos szignifikanciaszinten, szinte 0 az érték
#érdemes volt új változókat bevonni

