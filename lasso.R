# LASSO
set.seed(23)

# Przygotowanie danych treningowych
x_train <- model.matrix(hazardous ~ ., train_data)[, -1]
y_train <- as.numeric(train_data$hazardous) - 1     

# Przygotowanie danych testowych
x_test <- model.matrix(hazardous ~ ., test_data)[, -1]
y_test <- as.numeric(test_data$hazardous) - 1

# Budowa modelu LASSO
lasso_model <- glmnet(x_train, y_train, family = "binomial", alpha = 1)

# Optymalizacja lambda na zbiorze treningowym
lasso_cv_model <- cv.glmnet(x_train, y_train, family = "binomial", alpha = 1)

# Predykcja na zbiorze testowym
lasso_predictions <- predict(lasso_cv_model, newx = x_test, type = "response", s = "lambda.1se")

lasso_predicted_classes <- ifelse(lasso_predictions > 0.5, 1, 0)

lasso_accuracy <- mean(lasso_predicted_classes == y_test)

# Dokładność modelu
print(paste("Dokładność LASSO:", lasso_accuracy))


lasso_predictions <- factor(lasso_predicted_classes, levels = c(0, 1), labels = c("No", "Yes"))
lasso_real <- factor(y_test, levels = c(0, 1), labels = c("No", "Yes"))
final_confusion_test_lasso <- confusionMatrix(lasso_predictions, lasso_real, positive = "Yes")
print(final_confusion_test_lasso)


# Wyodrębnianie tabeli macierzy pomyłek
conf_matrix_lasso <- as.table(final_confusion_test_lasso$table)

# Przekształcenie macierzy korelacji do postaci, którą można użyć w ggplot
conf_matrix_long_lasso <- reshape2::melt(conf_matrix_lasso)

### WYKRES MAPA CIEPŁA ###

heatmap_plot_lasso <- ggplot(data = conf_matrix_long_lasso, aes(x = Reference, y = Prediction, fill = value)) +
  geom_tile() +
  geom_text(aes(label = value), color = "white", vjust = 1, size = 5, fontface = "bold") +
  scale_fill_viridis(option = "H", direction = -1) +
  labs(title = "Macierz pomyłek modelu LASSO", x = "Rzeczywiste wyniki", y = "Przewidywane wyniki", fill = "Liczba przypadków") +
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
print(heatmap_plot_lasso)

### WYKRES PREDYKCJI VS RZECZYWISTOŚĆ###

# Obliczanie procentów dla każdej grupy
prediction_percent_lasso <- data.frame(Actual = lasso_real, Predicted = lasso_predictions) %>%
  group_by(Actual, Predicted) %>%
  summarise(Count = n()) %>%
  mutate(Percentage = (Count / sum(Count)) * 100) %>%
  ungroup()

# Dodanie etykiet z procentami i liczebnością
prediction_percent_lasso <- prediction_percent_lasso %>%
  mutate(Label = sprintf("%.1f%% (%d)", Percentage, Count))

# Wykres
prediction_plot_percent_lasso <- ggplot(prediction_percent_lasso, aes(x = Actual, y = Percentage, fill = Predicted)) +
  geom_bar(stat = "identity", position = "dodge") +
  geom_text(aes(label = Label), position = position_dodge(width = 0.9), vjust = -0.3, size = 5) +
  labs(
    title = "Rzeczywistość vs Przewidywania - LASSO (Procenty)",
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
print(prediction_plot_percent_lasso)

### WYKRES WPŁYWU WSPÓŁCZYNNIKÓW ###

# Wyciąganie współczynników z modelu LASSO
coef_lasso <- coef(lasso_cv_model)

# Przekształcenie współczynników w ramkę danych
coef_lasso_df <- as.data.frame(as.matrix(coef_lasso))
colnames(coef_lasso_df) <- "Weight"

# Dodanie nazw zmiennych
coef_lasso_df$Variable <- rownames(coef_lasso_df)

# Usuwamy intercept
coef_lasso_df <- coef_lasso_df[-1, , drop = FALSE]

# Sortowanie według wartości bezwzględnych współczynników
coef_lasso_df <- coef_lasso_df[order(-abs(coef_lasso_df$Weight)), ]

# Wyświetlanie najlepszych cech 
top_coef_lasso <- coef_lasso_df[1:min(10, nrow(coef_lasso_df)), ]

# Mapowanie nazw zmiennych na polski
variable_translation <- c(
  "absolute_magnitude" = "Całkowita jasność",
  "est_diameter" = "Szacowana średnica",
  "miss_distance" = "(Odległość minimalna",
  "relative_velocity" = "Prędkość względna"
)

# Przekształcenie zmiennych w top_coef_lasso na polski
top_coef_lasso$Variable <- recode(top_coef_lasso$Variable, !!!variable_translation)

# Tworzenie wykresu
ggplot(top_coef_lasso, aes(x = reorder(Variable, Weight), y = Weight, fill = Weight > 0)) +
  geom_bar(stat = "identity", show.legend = FALSE) +
  coord_flip() +
  scale_fill_manual(values = c("TRUE" = "skyblue", "FALSE" = "salmon")) +
  labs(title = "Wpływ cech na przynależność do klas dla modelu LASSO", 
       x = "Zmienne", 
       y = "Wartość współczynnika") +
  scale_y_discrete(labels = c(
    "absolute_magnitude" = "Wielkość absolutna",
    "est_diameter" = "Średnia geometryczna średnicy",
    "miss_distance" = "Odległość przelotu",
    "relative_velocity" = "Prędkość względna")) +
  geom_text(aes(label = round(Weight, 2)), hjust = ifelse(top_coef_lasso$Weight > 0, -0.1, 1.1), color = "black", size = 5) + 
  theme_minimal() +
  theme(
    plot.title = element_text(size = 18, face = "bold", hjust = 0.5),  
    axis.title = element_text(size = 15, face = "bold"),              
    axis.text = element_text(size = 12, face = "bold"),               
    legend.title = element_text(size = 13, face = "bold"),            
    legend.text = element_text(size = 12)                            
  )

### WYKRES SŁUPKOWY PRZEDSTAWIAJĄCY METRYKI OCENY ###

metrics <- data.frame(
  Metric = c("Accuracy", "Sensitivity", "Specificity", "Positive Predictive Value", "Negative Predictive Value"),
  Value = c(
    final_confusion_test_lasso$overall['Accuracy'],
    final_confusion_test_lasso$byClass['Sensitivity'],
    final_confusion_test_lasso$byClass['Specificity'],
    final_confusion_test_lasso$byClass['Pos Pred Value'],
    final_confusion_test_lasso$byClass['Neg Pred Value']
  )
)

# Wykres słupkowy metryk
ggplot(metrics, aes(x = Metric, y = Value, fill = Metric)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = round(Value, 3)), vjust = -0.3, size = 5) +
  labs(title = "Wykres metryk modelu LASSO", x = "Metryki", y = "Wartość", fill = "Metryka") +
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
misclassifications <- data.frame(
  Prediction = c("False Negative", "False Positive"),
  Count = c(final_confusion_test_lasso$table[1,2], final_confusion_test_lasso$table[2,1])
)

# Wykres błędnych klasyfikacji
ggplot(misclassifications, aes(x = Prediction, y = Count, fill = Prediction)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = Count), vjust = -0.3, size = 5) +
  labs(title = "Błędne klasyfikacje modelu LASSO", x = "Typ błędu", y = "Liczba przypadków", fill = "Predykcja") +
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
