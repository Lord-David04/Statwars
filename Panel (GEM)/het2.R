setwd("C:/Users/csiko/Egyetem/5. félév/Panel")

paneladat <- read.csv("wagepan.csv")
pooled_ols <- lm(lwage~black+hisp+exper+hours+married+educ+union,
                 data=paneladat)

#Difference in Differences becslés
# --> időhatások kezelése RÖVID panelben (N >> T)

#időbeli trend az eredményváltozóban --> év dummy-kal
time_ols <- lm(lwage~black+hisp+exper+hours+married+educ+union+
                 as.factor(year),
               data=paneladat)
summary(time_ols)

#strukturális törés: hours hatása lwage-re megváltozott az idők során -->
#--> interakciós hatás

strukt_ols <- lm(lwage~black+hisp+exper+hours+married+educ+union+
                   as.factor(year)+as.factor(year)*hours,
                 data=paneladat)
summary(strukt_ols)

#hours hatás - 1980
(exp(8.276e-05)-1)*100 
#+0.008%

#hours hatás - 1981
(exp(8.276e-05-6.587e-05)-1)*100
#0,002%
#p-érték = 16% --> '81-es hours hatás NEM szignifikánsan eltérő a '80-astól

#hours hatás - 1987
(exp(8.276e-05-2.511e-04)-1)*100
#-0,017% (csökken a hatás, mert mínusz az együttható)
#minden szokásos szinten szignifikáns eltérés 1980-tól

#időbeli interakció = DiD becslés = Diff in Diff becslés

#pl. 1987-es interakciós együttható:

#[Átlagbér(hours=x, year=1987) - Átlagbér(hours=(x-1), year=1987)] - 
# - [Átlagbér(hours=x, year=1980) - Átlagbér(hours=(x-1), year=1980)]

#Chow-teszt --> interakciós tagok szignifikánsak-e együttesen
#H0: minden interakciós együttható = 0 --> Wald-féle F teszttel

anova(strukt_ols, time_ols)
#p-érték = 2.015e-08 --> H0 minden szok szinten elutasítható
#--> szignifikáns az interakciós hatás

#time_ols modell matematikai felírása:
summary(time_ols)
#y_it=B0+x_it*B+a_t+e_it

#Egyedhatások kezelése --> fixhatás modellek
#y_it=B0+x_it*B+a_i+e_it

#Egyedhatások kezelése --> egyed dummy-k: 545 ember --> 544 dummy --> "ez gombócból is sok"
#rövid a panel --> a túl sok egyed dummy túlparaméterez --> túlidentifikált a modell

#túl közel kerülünk ahhoz az állapothoz, ahol ugyanannyi megfigyelés van, mint ahány
#modellparaméter (együttható)
#OLS --> min(SSE): a fenti esetben az OLS megoldás, hogy 1 együttható = 1 megfigyelés predikciója
#--> SSE=0 --> végtelen sok együttható-megfigyelés páros képezhető --> végtelen sok megoldás

#Trükkök "százai"
#a) Within transzformáció ("fixhatású becslés"-nek hívják néha, de komolyabb emberek ezt nem használják)
#fix hatás a modell maga
#b) Random hatású becslés (itt ez valváltozót jelent)

#a) Within transzformáció

#y_it=B0+x_it*B+a_i+e_it

#y_átlag_i=SZUM_(t=1)_(T)[y_it]/T
#x_átlag_i=SZUM_(t=1)_(T)[x_it]/T

#now the monkey jumps into the water

#(y_it-y_átlag_i)=(B0-B0)+(x_it-x_átlag_i)*B+(a_i-a_i)+(e_it-e_átlag_i)

#Within --> csak azt modellezem 'i' egyedeken BELÜL milyen szóródás van
#külső belső szórás logika stat1

install.packages("plm")
library(plm)

within_modell <- plm(lwage~black+hisp+exper+hours+married+educ+union,
                        data=paneladat,
                     index=c("id", "year"), #kötött sorrend c(i,t)
                     model="within")
summary(within_modell)
#időben változó hatások maradtak csak
#időben állandók: black, hispan, educ, ezek kiestek

#Jobb-e ez, mint a sima OLS? --> spec. Wad-teszt, ahol H0: minden a_i=0
#a_i: egyedhatás
pFtest(within_modell, pooled_ols)
#p-value <2.2e-16 --> H1: van legalább 1 szignifikáns egyedhatás minden szok szinten

#együttható értelmezés
(exp(within_modell$coefficients)-1)*100

#B_exper=+6.83% --> Ha cet par (változatlan munkaóra, családi állapot és szakszerv tagság)
#                     nő a munkatapasztalat 1 évvel EGY ÁTLAGOS EGYED (MUNKAVÁLLALÓ) ESETÉN,
#                     akkor várhatóan 6,83%-kal nő a bér