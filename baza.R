library(readr)
library(glmnet)
library(grpreg)
library(ggplot2)
library(MASS)
library(dplyr)
library(caret)
library(glmnet)
library(viridis)
library(pls)
library(reshape2)
library(ggpubr)

df <- read_csv("neo.csv")

set.seed(23)

# Podział dane na grupy z hazardous = TRUE i hazardous = FALSE
haz_true <- df %>% filter(hazardous == TRUE)
haz_false <- df %>% filter(hazardous == FALSE)

# Ustalenie liczbę próbek: minimum liczby próbek w jednej grupie
n_samples <- min(nrow(haz_true), nrow(haz_false))

# Losowe próbkowanie z obu grup
sample_haz_true <- haz_true %>% sample_n(n_samples)
sample_haz_false <- haz_false %>% sample_n(n_samples)

# Połączenie próbek
df <- rbind(sample_haz_true, sample_haz_false)

# Średnia geometryczna najmniejszej i najwiekszej przkeątnej
df['est_diameter'] <- (df['est_diameter_min'] * df['est_diameter_max'])**0.5 

# Usunięcie niepotrzebnych kolumn
df <- df[, !names(df) %in% c('id', 'name', 'est_diameter_min', 'est_diameter_max', 'orbiting_body', 'sentry_object')]

# Konwersja zmiennych boolowskich na zmienną kategoryczną
df$hazardous <- as.factor(df$hazardous)

# Standaryzacja danych
numeric_columns <- sapply(df, is.numeric)
df_scaled <- df
df_scaled[numeric_columns] <- scale(df[numeric_columns])

# Podział na zbiór uczący i testowy
train_index <- sample(1:nrow(df_scaled), 0.8 * nrow(df_scaled))
train_data <- df_scaled[train_index, ]
train_data_uc<-df[train_index,]
test_data <- df_scaled[-train_index, ]

