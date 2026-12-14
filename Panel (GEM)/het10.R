setwd("C:/Users/csiko/Egyetem/5. félév/Panel")

paneladatok <- readxl::read_excel("scm_magyar_adatok.xlsx")
paneladatok

install.packages("tidyverse")
library(tidyverse)
install.packages("tidysynth")
library(tidysynth)

#Szintetikus kontroll módszer = SCM --> "Mi lenne ha...?" (counter factual)

#Surányi György: a magyar gazdasági növekedés 2002 után a felőletlen
#költségvetés miatt letért attól a növekedési pályától, amit potenciálisan
#el tudott volna érni

#2002: törés/beavatkozás a gazdaságpolitikába --> mi lett volna a
#gazdasági növekedés pályája, ha ez a beavatkozás nincs?

eleje <- 1990
vege <- 2008
beavatkozas <- 2002

szuk_adat <- paneladatok %>% filter(year >= eleje & year <= vege)

tanitas_ablak <- eleje:beavatkozas
tanitas_kozepe <- (beavatkozas + eleje)/2

szintetikus_kontroll <- szuk_adat %>%
  synthetic_control(outcome = gdp_pc_ppp,
                    unit = country,
                    time = year,
                    i_unit = "Hungary",
                    i_time = beavatkozas,
                    generate_placebos = TRUE) %>%
  generate_predictor(time_window = tanitas_ablak,
                     investment = mean(investment, na.rm = TRUE),
                     exports = mean(exports, na.rm = TRUE),
                     imports = mean(imports, na.rm = TRUE),
                     agriculture = mean(agriculture, na.rm = TRUE),
                     industry = mean(industry, na.rm = TRUE),
                     services = mean(services, na.rm = TRUE),
                     inlfation = mean(inflation, na.rm = TRUE)) %>%
  generate_predictor(time_window = eleje,
                     gdp_eleje = mean(gdp_pc_ppp, na.rm = TRUE)) %>%
  generate_predictor(time_window = tanitas_kozepe,
                     gdp_kozep = mean(gdp_pc_ppp, na.rm = TRUE)) %>%
  generate_predictor(time_window = beavatkozas,
                     gdp_vege = mean(gdp_pc_ppp, na.rm = TRUE)) %>%
  generate_weights(optimization_window = tanitas_ablak,
                   margin_ipop = 0.02, #optimális w_j-k mennyire mehetnek közel 0-hoz vagy 1-hez
                   bound_ipop = 6,
                   sigf_ipop = 7) %>%
  generate_control()

#mennyik lettek a v_m súlyok
grab_predictor_weights(szintetikus_kontroll)

#mennyik lettek a w_j súlyok? = mely országok adják a szintetikus Mo-t? = donor országok
sulyok <- grab_unit_weights(szintetikus_kontroll)

szintetikus_palya <- grab_synthetic_control(szintetikus_kontroll)
szintetikus_palya

ggplot(szintetikus_palya, aes(x = time_unit)) +
  geom_line(aes(y=real_y, linetype = "valós Magyarország")) +
  geom_line(aes(y=synth_y, linetype = "szintetikus Magyarország")) +
  scale_linetype_manual(values = c("solid", "dashed")) +
  geom_vline(xintercept = 2002, linetype = "dotted")
#konfidencia intervallum: blokkosított bootstrap eljárás
#random módon a donor országokat megkeverem
#ezzel újragenerálom a szintetikus pályát
#azokból lehet konf intet szerkeszteni


placebok <- grab_synthetic_control(szintetikus_kontroll, placebo = TRUE) %>%
  group_by(.id, .placebo) %>%
  summarise(rmse_pre = sqrt(mean((real_y - synth_y)[time_unit <= beavatkozas]^2)),
            rmse_post = sqrt(mean((real_y - synth_y)[time_unit > beavatkozas]^2)),
            .groups = "drop") %>%
  mutate(arany = rmse_post/rmse_pre) %>%
  arrange(desc(arany))
placebok