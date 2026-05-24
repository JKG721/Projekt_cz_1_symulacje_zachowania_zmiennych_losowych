# Wczytanie biblioteki ggplot2 (jeśli nie jest wczytana)
library(ggplot2)

# --- A. Wykres Q-Q plot dla małego m (m=1) ---
# Rozkład ten powinien być silnie nienormalny (skośny)
sample_m1 <- clt_cactus_data[clt_cactus_data$m_val == 1, "Mean_Sample"]

# Q-Q plot używający wbudowanej funkcji R
png("qqplot_m1.png", width = 800, height = 600)
qqnorm(sample_m1, main = "Q-Q Plot dla m=1 (Rozkład Geometryczny)",
       xlab = "Kwantyle Teoretyczne (Normalne)", 
       ylab = "Kwantyle Próbki")
# Dodanie linii diagonalnej do porównania
qqline(sample_m1, col = "red") 
dev.off()
cat("Zapisano Q-Q Plot dla m=1: qqplot_m1.png\n")

# --- B. Wykres Q-Q plot dla dużego m (m=30) ---
# Rozkład ten powinien być bliski normalnemu
sample_m30 <- clt_cactus_data[clt_cactus_data$m_val == 30, "Mean_Sample"]

# Q-Q plot używający wbudowanej funkcji R
png("qqplot_m30.png", width = 800, height = 600)
qqnorm(sample_m30, main = "Q-Q Plot dla m=30 (Po CLT)",
       xlab = "Kwantyle Teoretyczne (Normalne)", 
       ylab = "Kwantyle Próbki")
# Dodanie linii diagonalnej do porównania
qqline(sample_m30, col = "red") 
dev.off()
cat("Zapisano Q-Q Plot dla m=30: qqplot_m30.png\n")