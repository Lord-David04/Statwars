setwd("C:/Users/csiko/Documents/Egyetem/3. félév/Öko")

library(readxl)
berek <- read_excel("wage1.xls")

#csináltunk egy modellt, amiben benne volt a nem és a tapasztalat interakciója,
#valamint a tapasztalat kvadratikus hatása
modell1 <- lm(wage~educ+exper+tenure+nonwhite+female+married+
                female*exper+I(exper^2), data=berek)

summary(modell1)

#szükség van-e az eredményváltozó traszformálására?
library(ggplot2)
ggplot(berek, aes(x=wage))+geom_histogram()+theme_minimal()
#balra ferde, jobbra elnyúló
ggplot(berek, aes(x=log(wage)))+geom_histogram()+theme_minimal()
#sokkal közelebb van a szimmetrikushoz

ggplot(berek, aes(x=exper, y=wage))+geom_point()+theme_minimal()
ggplot(berek, aes(x=exper, y=log(wage)))+geom_point()+theme_minimal()+
  geom_smooth(method="loess")
#amit a két változó kapcsolatán javítani tud, hogy az értékek növelésével
#nem nyílik szét tölcsérszerűen a pontdiagram

#építsük meg a modellt a bérek logaritmusára
#belerakhatjuk azokat, amik eddig nem voltak szignifikánsak
modell2 <- lm(log(wage)~educ+exper+tenure+nonwhite+female+married+
                female*exper+I(exper^2), data=berek)
summary(modell2)
#nem változott a szignifikáns változók köre
#viszont az értelmezés változik
#pl nem értelmezzük az R^2-et

#oktatás hatása
modell2$coefficients[2]
exp(modell2$coefficients[2])
exp(coeftest(modell2)[2,1])
#ha az oktatásban eltöltött évek száma 1 évvel magasabb, akkor várhatóan
#8,5%-kal magasabb az órabér, ceteris paribus

#a tapasztalat marginális hatása
#e^(parciális derivált)

#Melyik modell a jobb?
broom::glance(modell1)
broom::glance(modell2)
#csak azokat a modelleket tudjuk összehasonlítani, ahol megegyezik az
#eredményváltozó, tehát innen egy mutató sem lesz jó

#Lehetséges mutatók (szintre visszaszámolva): SSE, Se^2 (reziduális variancia),
#Se (reziduális szórás), korrelációs index I=gyök(1-SSE/SST)

#Ramsey RESET teszt
library(lmtest)
resettest(modell1)
#H0: helyes a modellspecifikáció
#p-érték szinte 0, H0-t elvetjük, nem helyes a modellspecifikáció
#nem tudjuk miért, nem mondja meg a teszt
resettest(modell2)
#p-érték szinte 0, H0-t elvetjük, nem helyes a modellspecifikáció
#nem tudjuk miért, nem mondja meg a teszt

#esetleg nézzük meg a két modell hibatagját
ggplot(berek, aes(x=modell1$fitted.values, y=modell1$residuals))+geom_point()
#ezzel a hibataggal csak gond van, tökéletesen látszik innen is,
#hogy nem jó a modellspecifikáció
#van egy furcsa lineáris egyenesnek tűnő rész, de közben görbületet is látunk,
#illetve a becsült y növekedésével megnő a szórás, tölcsérszerűen
#nyílik szét
ggplot(berek, aes(x=modell2$fitted.values, y=modell2$residuals))+geom_point()
#ez sokkal közelebb van egy elfogadható hibataghoz
#az előző függvényformával kapcsolatos anomáliákból keveset fedezünk fel
#biztosan javítottuk a függvényformát a logaritmussal

#Itt megállunk egy pillanatra, és belátjuk, hogy a modell2 már valószínűleg
#csak úgy javítható, ha új, eddig nem szerepeltetett változókat veszünk
#fel a regresszióban.
#Mindig ott lebeg a fejünk felett a túlillesztés veszélye.

#Van-e multikollinearitás ebben a modellben?
#Mutatók: VIF és tolerancia
library(car)
round(vif(modell2), 3)
#tapasztalat és tapasztalat négyzete között van jelentős multikollinearitás
#nem meglepő, ez strukturális multikollinearitás
round(vif(modell2)[2], 3)
#értelmezés: a tapasztalat változó paraméterének becslési varianciája
#17,79-szeresére nőtt a multikollinearitás miatt

#tolerancia mutató
Tol_exper <- 1/vif(modell2)[2]
Tol_exper
#a tapasztalat 5,6% egyedi információtartalommal bír, amit a többi magyarázó
#változó nem képes magyarázni

#############FAT Data#########
fat <- read_excel("FAT_Data.xlsx")
summary(fat)
fat <- fat[fat$Fat>0,]

#építünk egy mindent bele modellt
zsirmodell <- lm(Fat~.,data=fat) #mindent bevesz magyarázó változónak
summary(zsirmodell)
#a magy. változók nagyon erősen összefüggnek egymással
#jelentős lehet a multikollinearitás a modellben
#Nagyon meglepő eredmények vannak, pl a súly, a BMI nem szignifikáns

#nézzük meg a korrelációt a magyarázó változók között
install.packages("corrplot")
library(corrplot)
corrplot(cor(fat[,2:15]), method="color")

#VIF mutatók
round(vif(zsirmodell),3)
#5 mutató esetén is jelentős a multikollinearitás
#a súly változó esetén 33,5 a mutató értéke, a súly változó paraméterbecsléséhez
#tartozó variancia 33,5-szörösére nőtt a multikollinearitás miatt
#Súly toleranciája
Tolsuly <- 1/vif(zsirmodell)[2]
Tolsuly
#3% egyedi információ tartalommal rendelkezik
#a súly varianciájának 97%-át képes megmagyarázni a többi magyarázó változó

#manuálisan
segedreg <- lm(Weight~Age+Height+BMI+Neck+Chest+Abdomen+Hip+Thigh+Knee+
                Ankle+Biceps+Forearm+Wrist, data=fat)
#segedreg <- lm(Weight~.-Fat, data=fat) ez ugyanaz
summary(segedreg)
tolsuly <- 1-summary(segedreg)$r.squared
vif <- 1/tolsuly
vif
#örülünk

#a magyarázó változókra felírt korrelációs mátrix inverzének főátlója
#a VIF mutatókat tartalmazza a változók sorrendjében
#Feladat: ezt kiszámolni

R <- solve(cor(fat[,2:15]))
vifj <- round(diag(solve(cor(fat[,2:15]))),3)
vifj