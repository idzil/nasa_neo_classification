cor_matrix <- cor(train_data_uc[, c("relative_velocity", "miss_distance", "absolute_magnitude", "est_diameter")])


# Nowe, czytelne nazwy zmiennych
variable_names <- c(
  "Relative Velocity",
  "Miss Distance",
  "Absolute Magnitude",
  "Estimated Diameter"
)

# Aktualizacja nazw w macierzy korelacji
rownames(cor_matrix) <- variable_names
colnames(cor_matrix) <- variable_names
cor_long <- melt(cor_matrix)

# Tworzenie mapy cieplnej z ggplot2
ggplot(cor_long, aes(x = Var1, y = Var2, fill = value)) +
  geom_tile(color = "white") + 
  scale_fill_gradientn(
    colors = c("#9b59b6", "#ecf0f1", "#e74c3c"), 
    limits = c(-1, 1),
    name = "Correlation"
  ) +
  geom_text(
    aes(label = round(value, 2)), 
    color = "white", 
    size = 5, 
    fontface = "bold",   # Pogrubiony tekst
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 13,face="bold"), # Ukośne etykiety na osi X
    axis.text.y = element_text(size = 13,face = "bold"),                       # Etykiety osi Y
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"), # Centrowany tytuł
    panel.grid = element_blank()                                 # Usunięcie siatki
  ) +
  labs(
    title = "Correlation Matrix",
    x = "",
    y = ""
  )


# Ogólne ustawienia stylu
theme_custom <- theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 18, face = "bold"),
    axis.title = element_text(size = 16,face = "bold"),
    axis.text = element_text(size = 14),
    legend.title = element_text(size = 12),
    legend.text = element_text(size = 10)
  )

#Tworzenie 4 histogramów
hist1 <- ggplot(train_data_uc, aes(x = relative_velocity)) + 
  geom_histogram(binwidth = 2500, fill = "blue", color = "white", alpha = 1) +
  ggtitle("Histogram of Relative Velocity") +
  xlab("Relative Velocity (km/h)") + 
  ylab("Frequency") +
  theme_custom

hist2 <- ggplot(train_data_uc, aes(x = miss_distance)) + 
  geom_histogram(binwidth = 1000000, fill = "green", color = "white", alpha = 0.7) +
  ggtitle("Histogram of Miss Distance") +
  xlab("Miss Distance (km)") + 
  ylab("Frequency") +
  theme_custom

hist3 <- ggplot(train_data_uc, aes(x = absolute_magnitude)) + 
  geom_histogram(binwidth = 0.5, fill = "purple", color = "white", alpha = 0.7) +
  ggtitle("Histogram of Absolute Magnitude") +
  xlab("Absolute Magnitude (mag)") + 
  ylab("Frequency") +
  theme_custom

hist4 <- ggplot(train_data_uc, aes(x = est_diameter)) + 
  geom_histogram(binwidth = 0.1, fill = "orange", color = "white", alpha = 0.7) +
  scale_x_log10() +
  ggtitle("Histogram of Estimated Diameter") +
  xlab("Estimated Diameter (km)") + 
  ylab("Frequency") +
  theme_custom

ggarrange(hist1, hist2, hist3, hist4, ncol = 2, nrow = 2)

# Tworzenie 4 boxplotów
box1 <- ggplot(train_data_uc, aes(x = hazardous, y = relative_velocity)) +
  geom_boxplot(fill = "blue", alpha = 0.5) +
  ggtitle("Boxplot of Relative Velocity by Hazardous") +
  xlab("Hazardous") + 
  ylab("Relative Velocity (km/h)") +
  theme_custom

box2 <- ggplot(train_data_uc, aes(x = hazardous, y = miss_distance)) +
  geom_boxplot(fill = "green", alpha = 0.5) +
  ggtitle("Boxplot of Miss Distance by Hazardous") +
  xlab("Hazardous") + 
  ylab("Miss Distance (km)") +
  theme_custom

box3 <- ggplot(train_data_uc, aes(x = hazardous, y = absolute_magnitude)) +
  geom_boxplot(fill = "purple", alpha = 0.5) +
  ggtitle("Boxplot of Absolute Magnitude by Hazardous") +
  xlab("Hazardous") + 
  ylab("Absolute Magnitude (mag)") +
  theme_custom

box4 <- ggplot(train_data_uc, aes(x = hazardous, y = est_diameter)) +
  geom_boxplot(fill = "orange", alpha = 0.5) +
  ggtitle("Boxplot of Estimated Diameter by Hazardous") +
  xlab("Hazardous") + 
  ylab("Estimated Diameter (km)") +
  scale_y_log10() +
  theme_custom

ggarrange(box1, box2, box3, box4, ncol = 2, nrow = 2)

# Tworzenie 4 QQ-plotów
qq4 <- ggplot(train_data_uc, aes(sample = log(est_diameter))) +
  stat_qq() +
  ggtitle("QQ-Plot for Estimated Diameter") +
  xlab("Theoretical Quantiles") +
  ylab("Sample Quantiles (log(km))") +
  theme_custom

qq2 <- ggplot(train_data_uc, aes(sample = miss_distance)) +
  stat_qq() +
  ggtitle("QQ-Plot for Miss Distance") +
  xlab("Theoretical Quantiles") +
  ylab("Sample Quantiles (km)") +
  theme_custom

qq1 <- ggplot(train_data_uc, aes(sample = relative_velocity)) +
  stat_qq() +
  ggtitle("QQ-Plot for Relative Velocity") +
  xlab("Theoretical Quantiles") +
  ylab("Sample Quantiles (km/h)") +
  theme_custom

qq3 <- ggplot(train_data_uc, aes(sample = absolute_magnitude)) +
  stat_qq() +
  ggtitle("QQ-Plot for Absolute Magnitude") +
  xlab("Theoretical Quantiles") +
  ylab("Sample Quantiles (mag)") +
  theme_custom

ggarrange(qq1, qq2, qq3, qq4, ncol = 2, nrow = 2)

#Tworzenie 6 scatter plotów
scatter1 <- ggplot(train_data_uc, aes(x = relative_velocity, y = miss_distance)) +
  geom_point(color = "blue", alpha = 0.5) +
  ggtitle("Scatter Plot of Relative Velocity vs Miss Distance") +
  xlab("Relative Velocity (km/h)") + 
  ylab("Miss Distance (km)") +
  scale_x_continuous(breaks = seq(0, 150000, by = 50000)) +  
  theme_custom

scatter2 <- ggplot(train_data_uc, aes(x = relative_velocity, y = absolute_magnitude)) +
  geom_point(color = "green", alpha = 0.5) +
  ggtitle("Scatter Plot of Relative Velocity vs Absolute Magnitude") +
  xlab("Relative Velocity (km/h)") + 
  ylab("Absolute Magnitude (mag)") +
  scale_x_continuous(breaks = seq(0, 150000, by = 50000)) + 
  theme_custom

scatter3 <- ggplot(train_data_uc, aes(x = miss_distance, y = absolute_magnitude)) +
  geom_point(color = "purple", alpha = 0.5) +
  ggtitle("Scatter Plot of Miss Distance vs Absolute Magnitude") +
  xlab("Miss Distance (km)") + 
  ylab("Absolute Magnitude (mag)") +
  theme_custom

scatter4 <- ggplot(train_data_uc, aes(x = relative_velocity, y = est_diameter)) +
  geom_point(color = "orange", alpha = 0.5) +
  scale_y_log10() +
  ggtitle("Scatter Plot of Relative Velocity vs Estimated Diameter") +
  xlab("Relative Velocity (km/h)") + 
  ylab("Estimated Diameter (km)") +
  scale_x_continuous(breaks = seq(0, 150000, by = 50000)) +  
  theme_custom

scatter5 <- ggplot(train_data_uc, aes(x = miss_distance, y = est_diameter)) +
  geom_point(color = "red", alpha = 0.5) +
  scale_y_log10() +
  ggtitle("Scatter Plot of Miss Distance vs Estimated Diameter") +
  xlab("Miss Distance (km)") + 
  ylab("Estimated Diameter (km)") +
  theme_custom

scatter6 <- ggplot(train_data_uc, aes(x = absolute_magnitude, y = est_diameter)) +
  geom_point(color = "brown", alpha = 0.5) +
  scale_y_log10() +
  ggtitle("Scatter Plot of Absolute Magnitude vs Estimated Diameter") +
  xlab("Absolute Magnitude (mag)") + 
  ylab("Estimated Diameter (km)") +
  theme_custom

ggarrange(scatter1, scatter2, scatter3, scatter4, scatter5, scatter6, ncol = 2, nrow = 3)



#Tworzenie 4 histogramów z uwzględnieniem zmiennej celu
hist_haz1 <- ggplot(train_data_uc, aes(x = relative_velocity, fill = hazardous)) + 
  geom_histogram(binwidth = 2500, position = "dodge") +
  ggtitle("Relative Velocity by Hazardous") +
  xlab("Relative Velocity (km/h)") + 
  ylab("Count") +
  theme_custom +
  theme(legend.position = "none")

hist_haz2 <- ggplot(train_data_uc, aes(x = miss_distance, fill = hazardous)) + 
  geom_histogram(binwidth = 1000000, position = "dodge") +
  ggtitle("Miss Distance by Hazardous") +
  xlab("Miss Distance (km)") + 
  ylab("Count") +
  theme_custom +
  theme(legend.position = "none")

hist_haz3 <- ggplot(train_data_uc, aes(x = absolute_magnitude, fill = hazardous)) + 
  geom_histogram(binwidth = 0.5, position = "dodge") +
  ggtitle("Absolute Magnitude by Hazardous") +
  xlab("Absolute Magnitude (mag)") + 
  ylab("Count") +
  theme_custom +
  theme(legend.position = "none")

hist_haz4 <- ggplot(train_data_uc, aes(x = est_diameter, fill = hazardous)) + 
  geom_histogram(binwidth = 0.1, position = "dodge") +
  scale_x_log10() +
  ggtitle("Estimated Diameter by Hazardous") +
  xlab("Estimated Diameter (km)") + 
  ylab("Count") +
  theme_custom +
  theme(legend.position = "none")

ggarrange(hist_haz1,hist_haz2,hist_haz3,hist_haz4,ncol=2,nrow=2,common.legend = TRUE,legend = "bottom")