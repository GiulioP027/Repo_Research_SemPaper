
# load

library(tidyverse)
library(readxl)
library(purrr)
library(dplyr)
library(ggplot2)
library(readr)

# tavole lingue -----
Tavole_Report_lingue_e_dialetti_24 <- read_excel("C:/Users/giuli/Desktop/Research/Tavole_Report_lingue-e-dialetti_24.xlsx", 
                                                 sheet = "Table1")

tav_lingregione_2024 <- Tavole_Report_lingue_e_dialetti_24
tav_lingmadre_2024 <-read_excel("C:/Users/giuli/Desktop/Research/Tavole_Report_lingue-e-dialetti_24.xlsx", 
                                sheet = "tav10")
tav_seriestorica_2024 <- read_excel("C:/Users/giuli/Desktop/Research/Tavole_Report_lingue-e-dialetti_24.xlsx", 
                                sheet = "tav24")
tav_lingregione_2015 <- read_excel("C:/Users/giuli/Desktop/Research/Lingue-e-dialetti_2015_Tavole.xlsx", 
                                sheet = "tav1")
tav_lingmadre_2015 <- read_excel("C:/Users/giuli/Desktop/Research/Lingue-e-dialetti_2015_Tavole.xlsx", 
                                sheet = "tav6")
# tavole elezioni ----

Camera_Italia_LivComune_22 <- read_delim("C:/Users/giuli/Desktop/Camera_Italia_LivComune_22.csv", 
                                         delim = ";", escape_double = FALSE, trim_ws = TRUE)

Camera_Italia22 <- Camera_Italia_LivComune_22
rm(Camera_Italia_LivComune_22)

camera_italia_20130224 <- read_delim("C:/Users/giuli/Desktop/camera-20130224/camera_italia-20130224.txt", 
                                     delim = ";", escape_double = FALSE, trim_ws = TRUE)
View(camera_italia_20130224)
Camera_Italia13 <- camera_italia_20130224
rm(camera_italia_20130224) 

save(Camera_Italia22, file = "Camera_Italia22.RData")
save(Camera_Italia13, file = "Camera_Italia13.RData")

# cleaning selecting data comuni ----


filtered22_df <- Camera_Italia22 |> 
  filter(`CIRC-REG` %in% c("LOMBARDIA", "TOSCANA", "CALABRIA"))
View(filtered22_df)
save(filtered22_df, file = "filtered22_df.RData")

Partiti22 <- unique(filtered22_df$DESCRLISTA)
unique(Partiti22)

Partiti22exD<- c("ALTERNATIVA PER L'ITALIA - NO GREEN PASS",
                 "FORZA DEL POPLO",
                 "ITALEXIT PER L'ITALIA",
                 "VITA")
Partiti22D<- c("LEGA PER SALVINI PREMIER",
              "FRATELLI D'ITALIA CON GIORGIA MELONI",
              "FORZA ITALIA",
              "NOI MODERATI/LUPI - TOTI - BRUGNARO - UDC"
              )


filtered13_df <- Camera_Italia13 |> 
  filter(`CIRCOSCRIZIONE` %in% c("LOMBARDIA 1", "LOMBARDIA 2", "LOMBARDIA 4", "LOMBARDIA 3", "TOSCANA", "CALABRIA"))
View(filtered13_df)
save(filtered13_df, file = "filtered13_df.RData")

Partiti13 <- unique(filtered13_df$LISTA)
unique(Partiti13)

Partiti13exD<- c("CASAPOUND ITALIA",
                 "FORZA NUOVA",
                 "FIAMMA TRICOLORE",
                 "LA DESTRA")
Partiti13D<- c("IL POPOLO DELLA LIBERTA'",
              "LEGA NORD",
              "FRATELLI D'ITALIA",
              "GRANDE SUD - MPA",
              "MIR - MODERATI IN RIVOLUZIONE",
              "INTESA POPOLARE",
              "IO AMO L'ITALIA"
              )

# Cleaning selecting data dialects ----

#  2024 ----

df_lingmadre_2024 <- tav_lingmadre_2024 %>%
    slice(5:n()) %>%
    select(1, 2, 3) %>%
    rename(regione = 1,
         italiano = 2,
         altra_lingua = 3) %>%
  mutate(italiano = as.numeric(italiano),
         altra_lingua = as.numeric(altra_lingua)) %>%
  filter(!if_all(c(italiano, altra_lingua), is.na))

# View the cleaned data, head(df_clean, 15)

view(df_lingmadre_2024)

save(df_lingmadre_2024, file = "df_lingmadre_2024.RData")

# First, let's see what we have after slicing
temp_df <- tav_seriestorica_2024 %>%
  slice(-c(1:3, 7:8))

nrow(temp_df)

head(temp_df, 10)

df_seriestorica_clean <- tav_seriestorica_2024 %>%
  slice(-c(1:3, 7:8)) %>%
  set_names(headers_clean) %>%
  mutate(ANNI = as.character(ANNI)) %>%
  mutate(across(-ANNI, as.numeric)) %>%
  select(!contains("NA"))

head(df_seriestorica_clean, 10)

str(df_seriestorica_clean)
view(df_seriestorica_clean)
save(df_seriestorica_clean, file = "df_seriestorica_clean.RData")

df_lingregione_2024 <- tav_lingregione_2024
save(df_lingregione_2024, file = "df_lingregione_2024.RData")
# 2015----

df_lingmadre_2015 <- tav_lingmadre_2015 %>%
  slice(5:n()) %>%
  select(1, 2, 3) %>%
  rename(regione = 1,
         italiano = 2,
         altra_lingua = 3) %>%
  mutate(italiano = as.numeric(gsub(",", ".", italiano)),
         altra_lingua = as.numeric(gsub(",", ".", altra_lingua))) %>%
  filter(!if_all(c(italiano, altra_lingua), is.na))

# View the cleaned data
head(df_lingmadre_2015, 10)

# Check structure
str(df_lingmadre_2015)
view(df_lingmadre_2015)

save(df_lingmadre_2015, file = "df_lingmadre_2015.RData")

# Regione ----

# Rename columns to remove the NA_ prefix and make them clearer
df_lingregione_2015 <- df_lingregione_2015 %>%
  rename(
    # In famiglia columns
    famiglia_dialetto = `NA_Solo.o.prevalentemente.dialetto`,
    famiglia_italiano_dialetto = `NA_Sia.italiano.che.dialetto`,
    famiglia_altra_lingua = `NA_Altra.lingua`,
    famiglia_altro = `NA_Altro`,
    
    # Con amici columns
    amici_dialetto = `NA_Solo.o.prevalentemente.dialetto.1`,
    amici_italiano_dialetto = `NA_Sia.italiano.che.dialetto.1`,
    amici_altra_lingua = `NA_Altra.lingua.1`,
    amici_altro = `NA_Altro.1`,
    
    # Con estranei columns
    estranei_dialetto = `NA_Solo.o.prevalentemente.dialetto.2`,
    estranei_italiano_dialetto = `NA_Sia.italiano.che.dialetto.2`,
    estranei_altra_lingua = `NA_Altra.lingua.2`,
    estranei_altro = `NA_Altro.2`
  ) %>%
  # Remove the columns that are all NA
  select(!contains("NA_NA"))

# View the cleaned data
head(df_lingregione_2015, 10)

# Check all column names
colnames(df_lingregione_2015)

view(df_lingregione_2015)
# Save it
save(df_lingregione_2015, file = "df_lingregione_2015.RData")

# Merging----

load("df_lingmadre_2024.RData")
load("df_lingregione_2024.RData")
load("df_seriestorica_clean.RData")
load("df_lingmadre_2015.RData")
load("df_lingregione_2015.RData")
load("filtered22_df.RData") # toscana, lombardia, calabria
load("filtered13_df.RData")

export_list <- list(
  df_lingmadre_2024 = df_lingmadre_2024,
  df_lingregione_2024 = df_lingregione_2024,
  df_seriestorica_clean = df_seriestorica_clean,
  df_lingmadre_2015 = df_lingmadre_2015,
  df_lingregione_2015 = df_lingregione_2015,
  filtered22_df = filtered22_df,
  filtered13_df = filtered13_df
)
# Export each data frame to a CSV file 

library(purrr)
library(readr)

walk2(export_list, names(export_list), ~ write_csv(.x, paste0(.y, ".csv")))

getwd(export_list)
