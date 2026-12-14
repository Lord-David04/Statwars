setwd("C:/Users/csiko/Egyetem/5. félév/Panel")

#b) Random hatású becslés
#"ha van időben állandó magy változó, ami mutat valami érdekeset, azt ne dobjuk ki"

#y_it=B0+x_it*B+a_i+e_it

#random hatású --> a_i-t NEM fix paraméterként kezeljük, hanem val. változóként (random variable)

#e_it ~ WN(0, szigma) --> val. változó
#a_i ~ WN(0, szigma_i) --> val. változó

#Random hatású esetben a hibatag u_it=a_i+e_it
#u_it ~ WN(0, GYÖK(szigma^2+szigma^2_i))
#szóráshányados

#lambda=1-GYÖK[szigma^2/(szigma^2+szigma^2_i)] --> egyedek KÖZTI szóródás
#hány százaléka a hibatag teljes szórdásának
#0 <= lambda <= 1

#futtat egy pooled OLS-t --> hibatag

#becslés szigma^2-re és szigma^2_i-re
#szigma^2 --> pooled OLS hibatagban az egyedeken BELÜLI átlagos variancia (WITHIN VARIANCIA)
#szigma^2_i --> pooled OLS hibatagban az egyedek KÖZÖTTI átlagos variancia (BETWEEN VARIANCIA)

#kvázi within transzformáció, majd OLS

#(y_it-lambda*y_átlag_i)=(B0-lambda*B0)+(x_it-lambda*x_átlag_i)*B+(a_i-lambda*a_i)+(e_it-lambda*e_átlag_i)
#új hibatag: u_it=(a_i-lambda*a_i)+(e_it-lambda*e_átlag_i)

random_hatas <- plm(lwage~black+hisp+exper+hours+married+educ+union,
                    data=paneladat,
                    index=c("id", "year"),
                    model="random")
?plm
summary(random_hatas)

#random hatású modell --> a_i egy része az összevont u_it hibatagban maradt
#EZ VESZÉLYES --> u_it hibatag korrelálhat azon X_it-kel, ahol az 'i' nagyon domináns
#--> ENDOGENITÁS VESZÉLY --> becsült B együtthatók TORZÍTOTTAK

#Kérdés: ez a potenciális endogenitás lényegesen "rosszabbá" teszi-e a random becslést
#a withinhez képest

#Átlagos négyzetes hiba = MSE = Bs^2 + SH^2
#SH: standard hiba
#Bs=Bias=Torzítás: sok vél. mintavételből a becsült B együtthatók a valódi
#hatás körül ingadoznak
#SH^2=becslési variancia: sok vél. mintavételből a becsült B-k várható eltérése az átlaguktól

#konzisztens becslés:  ha n-->oo, akkor MSE --> 0
#hatásos becslés: MSE kisebb, mint az alternatív becslési eljárások MSE-je

#Válasz: Hausman-teszt
#H0: random és within becslés egyaránt konzisztens, de a random hatásosabb
#H1: random az nem könzisztens (mert az endogenitás miatt van egy fix Bs-e)

phtest(within_modell, random_hatas)
#p-érték közel 0, minden szok szignifikancia szinten H1
#marad a within modell

#random hatás összehasonlítása pooled ols-sel (F teszt elméletben)

#Nescafé modell: 2 in 1 --> fix egyedhatások ÉS az időhatások 1 within transzformációban

#y_it=B0+x_it*B+a_i+b_t+e_it

#technikailag --> minden i-re: y_átlag_i és x_átlag_i egységesen változtatja a
#változó átlagos időbeli növekedési mértékével

#idődummy-k bevonását megspóroljuk

ketto_egyben <- plm(lwage~black+hisp+exper+hours+married+educ+union,
                   data=paneladat,
                   index=c("id", "year"), #kötött sorrend c(i,t)
                   model="within",
                   effect="twoways")
summary(ketto_egyben)