# REGRESJA LOGISTYCZNA
set.seed(23)

# Budowa modelu regresji logistycznej (klasyfikacja)
model_rl <- glm(hazardous ~ ., data = train_data, family = 'binomial')
summary(model_rl)
model_rl1 <- train(hazardous ~ ., data = train_data, method = "glm", family = "binomial")

# Ocena modelu na zbiorze testowym
rl_predictions <- predict(model_rl1, newdata = test_data, type = 'raw')

# Obliczenie błędu modelu
error_rate_rl <- mean(rl_predictions != test_data$hazardous)
print(paste("Dokładność modelu:", 1 - error_rate_rl))

# Predykcje
probabilities_rl <- predict(model_rl1, newdata = test_data, type = "prob")
probabilities_class_rl <- probabilities_rl[, "TRUE"]

# Klasyfikacja na podstawie progu 0.5
rl_predicted_classes <- ifelse(probabilities_class_rl > 0.5, 1, 0)

rl_predictions <- factor(rl_predicted_classes, levels = c(0, 1), labels = c("No", "Yes"))
rl_real <- factor(test_data$hazardous, levels = c("FALSE", "TRUE"), labels = c("No", "Yes"))
final_confusion_test_rl <- confusionMatrix(rl_predictions, rl_real, positive = "Yes")
print(final_confusion_test_rl)


# Wyodrębnianie tabeli macierzy pomyłek
conf_matrix_rl <- as.table(final_confusion_test_rl$table)

# Przekształcenie macierzy korelacji do postaci, którą można użyć w ggplot
conf_matrix_long_rl <- reshape2::melt(conf_matrix_rl)

# WYKRES MAPA CIEPŁA
heatmap_plot_rl <- ggplot(data = conf_matrix_long_rl, aes(x = Reference, y = Prediction, fill = value)) +
  geom_tile() +
  geom_text(aes(label = value), color = "white", vjust = 1, size = 5, fontface = "bold") + 
  scale_fill_viridis(option = "H", direction = -1) +
  labs(
    title = "Macierz pomyłek modelu Regresji Logistycznej",
    x = "Rzeczywiste wyniki",
    y = "Przewidywane wyniki",
    fill = "Liczba przypadków"
  ) +
  scale_x_discrete(labels = c("Yes" = "Obiekt stanowi zagrożenie", "No" = "Obiekt nie stanowi zagrożenia")) +
  scale_y_discrete(labels = c("Yes" = "Obiekt stanowi zagrożenie", "No" = "Obiekt nie stanowi zagrożenia")) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 18, face = "bold", hjust = 0.5),  
    axis.title = element_text(size = 15, face = "bold"),              
    axis.text = element_text(size = 12, face = "bold"),               
    legend.title = element_text(size = 13, face = "bold"),           
    legend.text = element_text(size = 12)                             
  )
print(heatmap_plot_rl)

# WYKRES PREDYKCJI VS RZECZYWISTOŚĆ

# Oblicz procenty dla każdej grupy
prediction_percent_rl <- data.frame(Actual = rl_real, Predicted = rl_predictions) %>%
  group_by(Actual, Predicted) %>%
  summarise(Count = n()) %>%
  mutate(Percentage = (Count / sum(Count)) * 100) %>%
  ungroup()

# Dodanie etykiet z procentami i liczebnością
prediction_percent_rl <- prediction_percent_rl %>%
  mutate(Label = sprintf("%.1f%% (%d)", Percentage, Count))

# Wykres
prediction_plot_percent_rl <- ggplot(prediction_percent_rl, aes(x = Actual, y = Percentage, fill = Predicted)) +
  geom_bar(stat = "identity", position = "dodge") +
  geom_text(aes(label = Label), position = position_dodge(width = 0.9), vjust = -0.3, size = 5) +
  labs(
    title = "Rzeczywistość vs Przewidywania - Regresja Logistyczna (Procenty)",
    x = "Rzeczywiste wyniki",
    y = "Procent",
    fill = "Przewidywane wyniki"
  ) +
  scale_fill_manual(
    values = c("Yes" = "skyblue", "No" = "salmon"),
    labels = c("Yes" = "Obiekt stanowi zagrożenie", "No" = "Obiekt nie stanowi zagrożenia")
  ) +
  scale_x_discrete(labels = c("Yes" = "Obiekt stanowi zagrożenie", "No" = "Obiekt nie stanowi zagrożenia")) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 18, face = "bold", hjust = 0.5),  
    axis.title = element_text(size = 15, face = "bold"),              
    axis.text = element_text(size = 12, face = "bold"),               
    legend.title = element_text(size = 13, face = "bold"),            
    legend.text = element_text(size = 12)                             
  )
print(prediction_plot_percent_rl)

# WYKRES WPŁYWU WSPÓŁCZYNNIKÓW

# Wyciąganie współczynników z modelu rl
coef_rl <- coef(model_rl1$finalModel)

# Przekształcenie współczynników w ramkę danych
coef_rl_df <- as.data.frame(as.matrix(coef_rl))
colnames(coef_rl_df) <- "Weight"

# Dodanie nazw zmiennych
coef_rl_df$Variable <- rownames(coef_rl_df)

# Usuwamy intercept (pierwszy wiersz)
coef_rl_df <- coef_rl_df[-1, , drop = FALSE]

# Sortowanie według wartości bezwzględnych współczynników
coef_rl_df <- coef_rl_df[order(-abs(coef_rl_df$Weight)), ]

# Wyświetlanie top cech (jeśli istnieje wystarczająca liczba)
top_coef_rl <- coef_rl_df[1:min(10, nrow(coef_rl_df)), ]


# Mapowanie nazw zmiennych na polski
variable_translation <- c(
  "absolute_magnitude" = "Całkowita jasność",
  "est_diameter" = "Szacowana średnica",
  "miss_distance" = "(Odległość minimalna",
  "relative_velocity" = "Prędkość względna"
)

# Przekształcenie zmiennych w top_coef_rl na polski
top_coef_rl$Variable <- recode(top_coef_rl$Variable, !!!variable_translation)

# Tworzenie wykresu
ggplot(top_coef_rl, aes(x = reorder(Variable, Weight), y = Weight, fill = Weight > 0)) +
  geom_bar(stat = "identity", show.legend = FALSE) +
  coord_flip() +  # Odwrócenie wykresu, aby zmienne były na osi y
  scale_fill_manual(values = c("TRUE" = "skyblue", "FALSE" = "salmon")) +
  labs(title = "Wpływ cech na przynależność do klas dla modelu Regresji Logistycznej", 
       x = "Zmienne", 
       y = "Wartość współczynnika") +
  scale_y_discrete(labels = c(
    "absolute_magnitude" = "Wielkość absolutna",
    "est_diameter" = "Średnia geometryczna średnicy",
    "miss_distance" = "Odległość przelotu",
    "relative_velocity" = "Prędkość względna")) +
  geom_text(aes(label = round(Weight, 2)), hjust = ifelse(top_coef_rl$Weight > 0, -0.1, 1.1), color = "black", size = 5) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 18, face = "bold", hjust = 0.5),  
    axis.title = element_text(size = 15, face = "bold"),             
    axis.text = element_text(size = 12, face = "bold"),              
    legend.title = element_text(size = 13, face = "bold"),           
    legend.text = element_text(size = 12)                           
  )

# WYKRES SŁUPKOWY PRZEDSTAWIAJĄCY METRYKI OCENY
metrics_rl <- data.frame(
  Metric = c("Accuracy", "Sensitivity", "Specificity", "Positive Predictive Value", "Negative Predictive Value"),
  Value = c(
    final_confusion_test_rl$overall['Accuracy'],
    final_confusion_test_rl$byClass['Sensitivity'],
    final_confusion_test_rl$byClass['Specificity'],
    final_confusion_test_rl$byClass['Pos Pred Value'],
    final_confusion_test_rl$byClass['Neg Pred Value']
  )
)

# Wykres słupkowy metryk
ggplot(metrics_rl, aes(x = Metric, y = Value, fill = Metric)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = round(Value, 3)), vjust = -0.3, size = 5) +
  labs(title = "Wykres metryk modelu Regresji Logistycznej", x = "Metryki", y = "Wartość", fill = "Metryka") +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 18, face = "bold", hjust = 0.5),  
    axis.title = element_text(size = 15, face = "bold"),              
    axis.text = element_text(size = 12, face = "bold"),               
    legend.title = element_text(size = 13, face = "bold"),            
    legend.text = element_text(size = 12)                             
  ) +
  scale_fill_manual(values = c(
    "Accuracy" = "#ffbe0b", 
    "Sensitivity" = "#fb5607", 
    "Specificity" = "#ff006e", 
    "Positive Predictive Value" = "#8338ec", 
    "Negative Predictive Value" = "#3a86ff"))


# WYKRES BŁĘDNYCH KLASYFIKACJI

# Dane do wykresu błędnych klasyfikacji
misclassifications_rl <- data.frame(
  Prediction = c("False Negative", "False Positive"),
  Count = c(final_confusion_test_rl$table[1,2], final_confusion_test_rl$table[2,1])
)

# Wykres błędnych klasyfikacji
ggplot(misclassifications_rl, aes(x = Prediction, y = Count, fill = Prediction)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = Count), vjust = -0.3, size = 5) +
  labs(title = "Błędne klasyfikacje modelu Regresji Logistycznej", x = "Typ błędu", y = "Liczba przypadków", fill = "Predykcja") +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 18, face = "bold", hjust = 0.5),  
    axis.title = element_text(size = 15, face = "bold"),              
    axis.text = element_text(size = 12, face = "bold"),               
    legend.title = element_text(size = 13, face = "bold"),            
    legend.text = element_text(size = 12)                             
  ) +
  scale_fill_manual(values = c(
    "False Negative" = "salmon",  
    "False Positive" = "skyblue"   
  ))
