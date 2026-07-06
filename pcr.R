#PCR
set.seed(23)

# Przygotowanie danych do modelu pcr
pcr_train_data <- train_data
pcr_test_data <- test_data
pcr_train_data$hazardous <- as.numeric(pcr_train_data$hazardous) - 1
pcr_test_data$hazardous <- as.numeric(pcr_test_data$hazardous) - 1

# Budowa modelu pcr
model_pcr <- pcr(hazardous ~ ., data = pcr_train_data,
                   ncomp = 4,
                   validation = "CV",
                   segments = 10)

# Predykcje modelu
pcr_predictions <- predict(model_pcr, newdata = pcr_test_data, type = 'response', ncomp = 4)

# Klasyfikacja na podstawie progu 0.5
pcr_predictions_classes <- ifelse(pcr_predictions > 0.5, 1, 0)

# Dokładność modelu
pcr_accuracy <- mean(pcr_predictions_classes == pcr_test_data$hazardous)
print(paste("Dokładność PCR:", pcr_accuracy))

pcr_predictions <- factor(pcr_predictions_classes, levels = c(0, 1), labels = c("No", "Yes"))
pcr_real <- factor(pcr_test_data$hazardous, levels = c(0, 1), labels = c("No", "Yes"))
final_confusion_test_pcr <- confusionMatrix(pcr_predictions, pcr_real, positive = "Yes")
print(final_confusion_test_pcr)


# Wyodrębnianie tabeli macierzy pomyłek
conf_matrix_pcr <- as.table(final_confusion_test_pcr$table)

# Przekształcenie macierzy korelacji do postaci, którą można użyć w ggplot
conf_matrix_long_pcr <- reshape2::melt(conf_matrix_pcr)

### WYKRES MAPA CIEPŁA ###

heatmap_plot_pcr <- ggplot(data = conf_matrix_long_pcr, aes(x = Reference, y = Prediction, fill = value)) +
  geom_tile() +
  geom_text(aes(label = value), color = "white", vjust = 1, size = 5, fontface = "bold") + 
  scale_fill_viridis(option = "H", direction = -1) +
  labs(
    title = "Macierz pomyłek modelu PCR",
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
print(heatmap_plot_pcr)

### WYKRES PREDYKCJI VS RZECZYWISTOŚĆ ###

# Obliczanie procentów dla każdej grupy
prediction_percent_pcr <- data.frame(Actual = pcr_real, Predicted = pcr_predictions) %>%
  group_by(Actual, Predicted) %>%
  summarise(Count = n()) %>%
  mutate(Percentage = (Count / sum(Count)) * 100) %>%
  ungroup()

# Dodanie etykiet z procentami i liczebnością
prediction_percent_pcr <- prediction_percent_pcr %>%
  mutate(Label = sprintf("%.1f%% (%d)", Percentage, Count))

# Wykres
prediction_plot_percent_pcr <- ggplot(prediction_percent_pcr, aes(x = Actual, y = Percentage, fill = Predicted)) +
  geom_bar(stat = "identity", position = "dodge") +
  geom_text(aes(label = Label), position = position_dodge(width = 0.9), vjust = -0.3, size = 5) +
  labs(
    title = "Rzeczywistość vs Przewidywania - PCR (Procenty)",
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
print(prediction_plot_percent_pcr)

### WYKRES WPŁYWU WSPÓŁCZYNNIKÓW ###

# Wyciąganie współczynników z modelu pcr
coef_pcr <- coef(model_pcr)

# Przekształcenie współczynników w ramkę danych
coef_pcr_df <- as.data.frame(as.matrix(coef_pcr))
colnames(coef_pcr_df) <- "Weight"

# Dodanie nazw zmiennych
coef_pcr_df$Variable <- rownames(coef_pcr)

# Sortowanie według wartości bezwzględnych współczynników
coef_pcr_df <- coef_pcr_df[order(-abs(coef_pcr_df$Weight)), ]

loadings(model_pcr)[,1:4]
Yloadings(model_pcr)[,1:4]
summary(model_pcr)

# Mapowanie nazw zmiennych na polski
variable_translation <- c(
  "absolute_magnitude" = "Całkowita jasność",
  "est_diameter" = "Szacowana średnica",
  "miss_distance" = "(Odległość minimalna",
  "relative_velocity" = "Prędkość względna"
)

# Przekształcenie zmiennych w coef_pcr_df na polski
coef_pcr_df$Variable <- recode(coef_pcr_df$Variable, !!!variable_translation)

# Tworzenie wykresu
ggplot(coef_pcr_df, aes(x = reorder(Variable, Weight), y = Weight, fill = Weight > 0)) +
  geom_bar(stat = "identity", show.legend = FALSE) +
  coord_flip() +  # Odwrócenie wykresu, aby zmienne były na osi y
  scale_fill_manual(values = c("TRUE" = "skyblue", "FALSE" = "salmon")) +
  labs(title = "Wpływ cech na przynależność do klas dla modelu PCR", 
       x = "Zmienne", 
       y = "Wartość współczynnika") +
  scale_y_discrete(labels = c(
    "absolute_magnitude" = "Wielkość absolutna",
    "est_diameter" = "Średnia geometryczna średnicy",
    "miss_distance" = "Odległość przelotu",
    "relative_velocity" = "Prędkość względna")) +
  geom_text(aes(label = round(Weight, 2)), hjust = ifelse(coef_pcr_df$Weight > 0, -0.1, 1.1), color = "black", size = 5) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 18, face = "bold", hjust = 0.5),  
    axis.title = element_text(size = 15, face = "bold"),              
    axis.text = element_text(size = 12, face = "bold"),               
    legend.title = element_text(size = 13, face = "bold"),            
    legend.text = element_text(size = 12)                             
  )

### WYKRES SŁUPKOWY PRZEDSTAWIAJĄCY METRYKI OCENY ###

metrics_pcr <- data.frame(
  Metric = c("Accuracy", "Sensitivity", "Specificity", "Positive Predictive Value", "Negative Predictive Value"),
  Value = c(
    final_confusion_test_pcr$overall['Accuracy'],
    final_confusion_test_pcr$byClass['Sensitivity'],
    final_confusion_test_pcr$byClass['Specificity'],
    final_confusion_test_pcr$byClass['Pos Pred Value'],
    final_confusion_test_pcr$byClass['Neg Pred Value']
  )
)

# Wykres słupkowy metryk
ggplot(metrics_pcr, aes(x = Metric, y = Value, fill = Metric)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = round(Value, 3)), vjust = -0.3, size = 5) +
  labs(title = "Wykres metryk modelu PCR", x = "Metryki", y = "Wartość", fill = "Metryka") +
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

### WYKRES BŁĘDNYCH KLASYFIKACJI ###

# Dane do wykresu błędnych klasyfikacji
misclassifications_pcr <- data.frame(
  Prediction = c("False Negative", "False Positive"),
  Count = c(final_confusion_test_pcr$table[1,2], final_confusion_test_pcr$table[2,1])
)

# Wykres błędnych klasyfikacji
ggplot(misclassifications_pcr, aes(x = Prediction, y = Count, fill = Prediction)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = Count), vjust = -0.3, size = 5) +
  labs(title = "Błędne klasyfikacje modelu PCR", x = "Typ błędu", y = "Liczba przypadków", fill = "Predykcja") +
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

