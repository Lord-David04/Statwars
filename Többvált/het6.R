setwd("C:/Users/csiko/Egyetem/5. félév/Többvált")

##A gyakorlat során az alábbi csomagokat fogjuk használni:
install.packages("mctest")
library(mctest)
install.packages("readxl")
library(readxl)
install.packages("haven")
library(haven)
install.packages("psych")
library(psych)
install.packages("ggcorrplot")
library(ggcorrplot)
install.packages("pls")
library(pls)
install.packages("Metrics")
library(Metrics)
#--------------------------------------------------------------------------------------
#Importáljuk a "FAT" adatbázist a FAT_Data.xlsx fájlból
#Az adatbázis 252 amerikai férfiról tartalmaz 15 változót

#Fat: Zsírszövetek aránya (izomszövetek %-ában)
#Age: Kor (év)
#Weight: Súly (lbs)
#Height: Magasság (inch)
#BMI: Testtömeg index (kg/m2)
#Neck: Nyak kerülete (cm)
#Chest: Mellkas kerülete (cm)
#Abdomen: Has kerülete (cm)
#Hip: Csípő kerülete (cm)
#Thigh: Comb kerülete (cm)
#Knee: Térd kerülete (cm)
#Ankle: Boka kerülete (cm)
#Biceps: Bicepsz kerülete (cm)
#Forearm: Alkar kerülete (cm)
#Wrist: Csukló kerülete (cm)

FAT <- read_excel("FAT_Data.xlsx")

#Illesszünk OLS regressziót a zsírszövetek arányára, úgy, hogy az összes többi változót
#fölhasználjuk magyarázóváltozóként
model_1 <- lm(Fat ~ ., data = FAT)
summary(model_1)

#Az eredmények kicsit gyanúsak, nagyon sok a nem szignifikáns változónk
#Például a BMI nem magyarázza szignifikánsan a zsírszövetek arányát?

#Nézzük meg a változóink korrelációs mátrixát
korr <- cor(FAT)
korr
ggcorrplot(korr)

#A magyarázóváltozók erősebben korrelálnak egymással, mint a függő változóval
#Ez nem meglepő a változók jellege miatt
#Erős multikollinearitásra számíthatunk

#Az mctest package imcdiag függvényét használva az "egyedi" (változónkénti) multikollinearitás mutatóit kapjuk vissza
diagnostics <- imcdiag(model_1)

diagnostics


#Nagyon sok mutatót láthatunk, melyek közül az első kettő a VIF és a tolerancia
#Azt is kiírja az eredmény, hogy mely változók lehetnek nem szignifikánsak a multikollinearitás miatt

#A mutatók kérhetőek egyesével is
VIFs <- imcdiag(model_1, method = "VIF")

VIFs

#Láthatjuk, hogy hol detektált az adott mutató zavaró multikollinearitást
#Az ehhez tartozó küszöbök minden egyes mutatóra külön módosíthatóak a függvényben
VIFs_mod <- imcdiag(model_1, method = "VIF", vif = 15)

VIFs_mod

#Nem szerepelt azonban az előző függvény outputjában a CI mutató, és a hozzá tartozó variancia hányad elemzés
#Ezt az eigprop függvény segítségével tudjuk lekérni
vardecomp <- eigprop(model_1)

vardecomp

#Láthatjuk a teljes variancia hányad vizsgálatot, a sajátértékeket és a CI értékeket
#Azt is kiemeli az output, hogy mely változók variancia hányada volt 0,5 fölött adott tengelyre vonatkozóan
#A 0,5-ös küszöb persze módosítható

vardecomp2 <- eigprop(model_1, prop = 0.6)

vardecomp2

#Az egyes részeredményeket külön is kérhetjük
CIs <- eigprop(model_1)$ci
CIs
EVs <- eigprop(model_1)$ev
EVs
decomp <- eigprop(model_1)$pi
decomp


#Nem változónkénti, hanem átfogó mutatókat ad vissza az omcdiag függvény
overalldiagnostics <- omcdiag(model_1)

overalldiagnostics
#Minden mutató multikollinearitást detektál
#X^TX determinánsa közelítőleg 0 (közel egzakt multikollinearitás), a kondíciós szám a legnagyobb CI
#--------------------------------------------------------------------------------------------------------------------------------------

#Importáljuk az "Employee" adatbázist, ami SPSS adatfájlként van elmentve
#Ez egy vállalat 474 munkavállalójáról tartalmaz 9 lényeges változót (illetve további technikai változókat, mint például az ID)

#gender: nem
#bdate: születési idő
#educ: iskolázottság (években)
#jobcat: a munka típusa, kódolása: 1 - irodai munkás, 2 - technikus, 3 - menedzser
#salary: jelenlegi fizetés
#salbegin: kezdeti fizetés, amikor a cég fölvette a dolgozót
#jobtime: mióta dolgozik a cégnél (hónapokban)
#prevexp: korábbi tapasztalat (hónapokban)
#minority: valamilyen kisebbséghez tartozik (1, ha igen, 0, ha nem)



Employee <- read_sav("Employee_data.sav")

#Építsünk egy regressziós modellt a jelenlegi fizetésre a kezdőfizetés, korábbi tapasztalat és felvételtől eltelt idő magyarázóváltozókkal
model_employee <- lm(salary~salbegin+jobtime+prevexp, data = Employee)

summary(model_employee)

#Minden szignifikáns
#A korábbi tapasztalat negatív együtthatója érdekes lehet, de ez is magyarázható. Hogyan?

#Nézzük azért meg a multikollinearitásra vonatkozó diagnosztikai mutatóinkat
imcdiag(model_employee)

#Semmi gyanúsat nem látunk

#Nézzük az átfogó mutatókat
omcdiag(model_employee)

#Szintén minden rendben

#Nézzünk rá a variancia hányad elemzésre is
eigprop(model_employee)

#extra, órán írtuk
hist(Employee$jobtime)
boxplot(Employee$jobtime, ylim=c(0,110))

#Itt érdekes eredményt látunk. A konstans és a jobtime változók varianciáját legjobban egy magas CI-vel rendelkező tengely magyarázza
#Mit jelenthet ez? (ez még az eigprop-ra vonatkozik)

#Hagyjuk ki a jobtime változót a modellből, és futtassuk így újra a regressziót!
model2_employee <- lm(salary~salbegin+prevexp, data = Employee)

summary(model2_employee)

#A modell magyarázó ereje szinte semmit nem csökkent

#Nézzük meg most is a diagnosztikákat
imcdiag(model2_employee)

omcdiag(model2_employee)

eigprop(model2_employee)

Employee$jobtime-80 -> Employee$jobtime2
model3_employee <- lm(salary~salbegin+prevexp+jobtime2, data = Employee)
summary(model3_employee)

#Most semmilyen meglepetést nem láthatunk (a CI értékek mind alacsonyak)
#------------------------------------------------------------------------------------------------

#Principal component regression (PCR)
#Vizsgáljuk meg a módszert a FAT adatbázison!

#Először is nézzünk rá a scree plotra, hogy ez alapján hány főkomponenst képeznénk
scree(FAT[,2:15])

#Kaiser-kritérium alapján 3, a scree plot alapján 2 főkomponenst választanánk

#Nézzük először a két főkomponens esetét
PCA_FAT <- principal(FAT[2:15],nfactors = 2, rotate = "none")

PCA_FAT

#Az első főkomponenssel minden erősen korrelál kivéve a kor és a magasság
#A második főkomponens értéke nagy, ha idős és alacsony a vizsgált egyén

#Ez még jobban látszik, ha módosítunk a "kis korreláció" küszöbén
print(PCA_FAT$loadings, cut = 0)
print(PCA_FAT$loadings, cut = 0.3)

#Mi a helyzet, ha 3 főkomponenst kérünk?
PCA_FAT2 <- principal(FAT[2:15],nfactors = 3, rotate = "none")

PCA_FAT2

print(PCA_FAT2$loadings, cut = 0.3)

#A harmadik főkomponens közepesen korrelál a korral, a magassággal, csukló kerületével és negatívan a comb kerületével
#Ez inkább csak nehezíti az értelmezéseket, maradjunk két főkomponensnél

#Mentsük el a főkomponensek score-jait, és futtassunk így regressziót
FAT$PC1 <- PCA_FAT$scores[,1]
FAT$PC2 <- PCA_FAT$scores[,2]

#Futtassunk regressziót a zsírszövet arányára a főkomponensek segítségével
PCR_FAT <- lm(Fat~PC1 + PC2, data = FAT)
summary(PCR_FAT)

#A modell magyarázó ereje erősen csökkent

#Cserébe megnézhetjük a multikollinearitási diagnosztikákat
imcdiag(PCR_FAT)
omcdiag(PCR_FAT)
eigprop(PCR_FAT)

#Használható a pls package pcr függvénye is
PCR_FAT2 <- pcr(Fat ~., scale=TRUE, data = FAT[,1:15]) #A scale paraméter a PCA-hoz kell
summary(PCR_FAT2)

#Szedjük az adatokat két részre: train és test adathalmaz
idx <- floor(0.75*nrow(FAT))

#Seed beállítása a reprodukálhatóság érdekében
set.seed(1000)

train_ind <- sample(seq_len(nrow(FAT)),size = idx)
train <- FAT[train_ind,]
test <- FAT[-train_ind,]

#Ez után keresztvalidációt végezhetünk a függvénnyel
PCR_FAT2 <- pcr(Fat ~., scale=TRUE, data = train, validation = "CV")
summary(PCR_FAT2)

#Előrejelezhetünk
pcr_pred <- predict(PCR_FAT2, test, ncomp = 2)
#És kiértékelhetjük az előrejelzést
rmse(actual = test$Fat, predicted = as.numeric(pcr_pred))