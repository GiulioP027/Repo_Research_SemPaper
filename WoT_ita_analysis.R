# 0.1 Library ----

library(readxl)
library(dplyr)
library(ggplot2)
library(stringr)
library(tidyverse)


# PARTE A - REGIONS ----

# lingua regione 2015

print(n=24, x = df_lingregione_2015) 


df_LrClean_15 <- df_lingregione_2015 %>%
  filter(!str_detect(REGIONI, "Italia"),
         !str_detect(REGIONI, "Fonte"))
View(df_LrClean_15)

toscana_value <- df_LrClean_15 |> 
  filter(REGIONI == "Toscana") |> 
  pull(famiglia_dialetto)

# distanza dialetto toscana + scaled 15

df_LrClean_15 <- df_LrClean_15 %>%
  mutate(distance15 = famiglia_dialetto - toscana_value)
View(df_LrClean_15)

df_LrClean_15 <- df_LrClean_15 %>%
  mutate(distance_scaled15 = scale(distance15)) 
View(df_LrClean_15)

# lingua regione 2024

print(n=38, x = df_lingregione_2024)

df_lingregione_2024 <- df_lingregione_2024 %>%
  rename(regioni = `REGIONE, RIPARTIZIONE, TIPO DI COMUNE`)

df_LrClean_24 <- df_lingregione_2024 %>%
  filter(
    !is.na(regioni),
    !regioni %in% c("REGIONE",
                 "RIPARTIZIONE",
                 "TIPO DI COMUNE",
                 "Nord-Ovest",
                 "Nord-Est",
                 "Centro",
                 "Sud",
                 "Isole",
                 "Italia")
  )
View(df_LrClean_24)  

df_LrClean_24 <- df_LrClean_24 %>%
  mutate(Fpd = as.numeric(Fpd))

# distanza dialetto toscana + scaled 24

toscana_value24 <- df_LrClean_24 |> 
  filter(regioni == "Toscana") |> 
  pull(Fpd)

df_LrClean_24 <- df_LrClean_24 %>%
  mutate(distance24 = Fpd - toscana_value24) |> 
  mutate(distance_scaled24 = scale(distance24))
view(df_LrClean_24)


# Df Finale e delta dialetto

Final_dial <- df_LrClean_15 %>%
  left_join(df_LrClean_24,
            by = c("REGIONI"= "regioni"))

Final_dial <- Final_dial |> 
  mutate(delta_dialetto = Fpd - famiglia_dialetto)
View(Final_dial)

save(Final_dial, file = "Final_dial.RData")


Final_dial <- Final_dial %>%
  mutate(
    REGIONI = str_to_upper(REGIONI),
    REGIONI = str_replace_all(REGIONI, "-", " "),
    
    REGIONI = case_when(
      REGIONI %in% c("BOLZANO/BOZEN", "TRENTO", "TRENTINO ALTO ADIGE") ~ "TRENTINO ALTO ADIGE",
      REGIONI %in% c("VALLE D'AOSTA/VALLÉE D'AOSTE", "VALLE D'AOSTA") ~ "VALLE D'AOSTA",
      REGIONI %in% c("EMILIA ROMAGNA", "EMILIA-ROMAGNA") ~ "EMILIA ROMAGNA",
      TRUE ~ REGIONI
    )
  )

Final_dial <- Final_dial %>%
  group_by(REGIONI) %>%
  summarise(across(where(is.numeric), mean, na.rm = TRUE))

# PARTE B - VOTO ----

# Partiti destra

Partiti13D<- c("LEGA NORD",
               "FRATELLI D'ITALIA"
               )

destre13 <- Camera_Italia13 |> 
  filter(LISTA %in% Partiti13D)

save(destre13, file = "destre13.RData")

Partiti22D<- c("LEGA PER SALVINI PREMIER",
               "FRATELLI D'ITALIA CON GIORGIA MELONI")
print(n=38, x = Camera_Italia22, width = 100)

destre22 <- Camera_Italia22 |>
  filter(DESCRLISTA %in% Partiti22D)
save(destre22, file = "destre22.RData")

# aggragati regione

view(destre13)

DXreg_2013 <- destre13 %>%
  mutate(circoscrizione = str_remove(CIRCOSCRIZIONE, " [0-9]+")) %>%
  group_by(circoscrizione) %>%
  summarise(
    voti = sum(VOTI_LISTA, na.rm=TRUE),
    votanti = sum(VOTANTI, na.rm=TRUE)
  ) %>%
  mutate(vote_share_2013 = voti / votanti)


View(DXreg_2013)

DXreg_2022 <- destre22 %>%
  mutate(circ_reg = str_remove(`CIRC-REG`, " [0-9]+")) %>%
  group_by(circ_reg) %>%
  summarise(
    voti = sum(VOTILISTA, na.rm=TRUE),
    votanti = sum(VOTANTITOT, na.rm=TRUE)
  ) %>%
  mutate(vote_share_2022 = voti / votanti)
View(DXreg_2022)

# PARTE C - JOINING DATASETS ----

unique(Final_dial$REGIONI)
unique(DXreg_2013$REGIONE)
unique(DXreg_2022$REGIONE)

library(dplyr)
library(stringr)


Final_dial <- Final_dial %>%
  mutate(REGIONI = str_to_upper(REGIONI) %>% str_trim())

DXreg_2013 <- DXreg_2013 %>%
  mutate(REGIONI = str_to_upper(circoscrizione) %>% str_trim())

DXreg_2022 <- DXreg_2022 %>%
  mutate(REGIONI = str_to_upper(circ_reg) %>% str_trim())


Df_final <- Final_dial %>%
  left_join(DXreg_2013, 
            by = c("REGIONI"= "circoscrizione")) %>%
  left_join(DXreg_2022, 
            by = c("REGIONI"= "circ_reg"))
View(Df_final)
save(Df_final, file = "Df_final.RData")

# PARTE D - Analisi----

Df_final <- Df_final |> 
  mutate(delta_vote_share = vote_share_2022 - vote_share_2013)
View(Df_final)  

# plot

ggplot(Df_final, aes(x=distance_scaled15,
                       y=vote_share_2022)) +
  geom_point() +
  geom_smooth(method="lm") +
  theme_minimal()

# regressioni

# Eff Storico 

model1 <- lm(vote_share_2013 ~ distance_scaled15,
             data=Df_final)
summary(model1)

# Eff Aggiornato

model2 <- lm(vote_share_2022 ~ distance_scaled24,
                 data=Df_final)
summary(model2)

# Delta voto vs Storico

model3 <- lm(delta_vote_share ~ distance_scaled15,
                 data=Df_final)
summary(model3)

# Delta voto vs aggiornato

model4 <- lm(delta_vote_share ~ distance_scaled24,
             data=Df_final)
summary(model4)

# Combinato

model5 <- lm(delta_vote_share ~ distance_scaled15 + distance_scaled24,
             data=Df_final)

summary(model5)

# Finale

# PARTE E - Serie storica ----

print(df_seriestorica)

df_seriestorica<- df_seriestorica_clean %>%
  slice(1:4)  

persistence <- df_seriestorica %>%
  group_by(ANNI) %>%
  summarise(persistence =
              mean(Solo.o.prevalen.temente.dialetto, na.rm=TRUE))
View(persistence)

df_seriestorica <- df_seriestorica %>%
  mutate(Year = as.numeric(str_extract(ANNI, "^\\d{4}")))

ggplot(df_seriestorica, aes(x = Year)) +
  geom_line(aes(y = Solo.o.prevalen.temente.italiano, color = "Italian"), linewidth = 1.2) +
  geom_point(aes(y = Solo.o.prevalen.temente.italiano, color = "Italian"), size = 3) +
  geom_line(aes(y = Solo.o.prevalen.temente.dialetto, color = "Dialect"), linewidth = 1.2) +
  geom_point(aes(y = Solo.o.prevalen.temente.dialetto, color = "Dialect"), size = 3) +
  scale_color_manual(
    name = "Language",
    values = c("Italian" = "red", "Dialect" = "darkgreen")
  ) +
  labs(
    title = "Use of Italian and Dialect in Italy (1987–2024)",
    x = "Year",
    y = "Share of population (%)"
  ) +
  theme_minimal()



 