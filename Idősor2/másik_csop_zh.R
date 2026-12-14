setwd("C:/Users/csiko/Egyetem/5. félév/Idősor2")

library(readxl)
arima <- read_excel("arimaA.xlsx")

#stacionaritás vizsgálat
arima <- ts(arima$Y)
plot(arima)
library(tseries)
tseries::adf.test(arima)
#egységgyök
tseries::kpss.test(arima)
#egységgyök
d_adat <- diff(arima)[-1]
d_adat <- ts(d_adat)
plot(d_adat)
#van, nem állandó a variancia, az elején alacsony, majd megnő az értéke exponenciálisan
#ez a növekmény fennmarad

#logdifferencia képzés
ld_adat <- diff(log(ts(arima)))[-1]
plot(ts(ld_adat))
#ez már stacionernek tűnik

#acf, pacf
acf(ld_adat)
#MA(1)-re utal
pacf(ld_adat)
#AR(1) vagy AR(2)

#lehetséges: ARMA(2,1), ARMA(1,1), AR(2), AR(1), MA(1)

AIC()
BIC()