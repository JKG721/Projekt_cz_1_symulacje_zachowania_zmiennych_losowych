# Wczytanie wymaganych pakietów
library(moments)
library(ggplot2)

# --- A. Definicje i Parametry ---

# Prawdopodobieństwo sukcesu (wzrostu kaktusa): p = 1/25 = 0.04
p_cactus <- 1/25  
n_vec <- c(10, 50, 100, 500, 1000, 5000) # Wielkości prób (N)
K <- 1000 # Liczba replikacji Monte Carlo

# Wartości teoretyczne
teor_mean <- 1/p_cactus
teor_var <- (1 - p_cactus) / p_cactus^2
teor_skew <- (2 - p_cactus) / sqrt(teor_var)
teor_kurt <- 6 + (p_cactus^2 / (1 - p_cactus)) # Nadwyżkowa kurtoza to (kurt - 3)

errors_df <- data.frame() # Inicjalizacja pustej ramki danych

# Wektor z teoretycznymi wartościami dla łatwiejszego obliczania MAPE w pętli
teor_values <- c(teor_mean, teor_var, teor_skew, teor_kurt) 
names(teor_values) <- c("Mean", "Variance", "Skewness", "Kurtosis")

# --- B. Pętla Symulacyjna (Obliczenia MAE, RMSE, MAPE) ---

for (n in n_vec) {
  estimations <- matrix(NA, nrow = K, ncol = 4) 
  colnames(estimations) <- c("Mean", "Variance", "Skewness", "Kurtosis")
  
  for (k in 1:K) {
    # Losowanie próby kaktusa
    sample_k <- rgeom(n, p_cactus) + 1 
    
    # Obliczanie estymatorów
    estimations[k, "Mean"] <- mean(sample_k)
    estimations[k, "Variance"] <- var(sample_k)
    estimations[k, "Skewness"] <- skewness(sample_k)
    estimations[k, "Kurtosis"] <- kurtosis(sample_k) - 3 
  }
  
  # Obliczanie błędów dla wszystkich 4 parametrów
  current_mae <- numeric(4)
  current_rmse <- numeric(4)
  current_mape <- numeric(4)
  
  for (i in 1:4) {
    param_name <- colnames(estimations)[i]
    teor_val <- teor_values[param_name]
    
    # MAE
    current_mae[i] <- mean(abs(estimations[, i] - teor_val))
    
    # RMSE
    current_rmse[i] <- sqrt(mean((estimations[, i] - teor_val)^2))
    
    # MAPE (wyrażone w procentach, dlatego * 100)
    # Sprawdzamy, czy wartość teoretyczna nie jest zbyt bliska zeru (co nie jest problemem w tym projekcie)
    current_mape[i] <- mean(abs((estimations[, i] - teor_val) / teor_val)) * 100 
  }
  
  # Zapisanie wyników
  current_errors <- data.frame(
    N = n,
    Parametr = names(teor_values),
    MAE = current_mae,
    RMSE = current_rmse,
    MAPE = current_mape # Nowa kolumna
  )
  errors_df <- rbind(errors_df, current_errors)
}

print("Tabela Błędów Estymacji:")
print(errors_df)
write.csv(errors_df, "errors_data_full.csv", row.names = FALSE)


# --- C. Wizualizacja Wyników  ---

# 1. Wykres MAE vs. N
plot_mae <- ggplot(errors_df, aes(x = N, y = MAE)) +
  geom_line(color = "#3498db", linewidth = 1) + geom_point(color = "#2c3e50", size = 2) +
  scale_x_log10(breaks = n_vec) + facet_wrap(~ Parametr, scales = "free_y", ncol = 2) + 
  labs(title = "MAE vs. Wielkość Próby (N)", x = "Wielkość Próby (N) (skala logarytmiczna)",
       y = "MAE (Średni Błąd Bezwzględny)") + theme_minimal()
ggsave("mae_vs_n.png", plot = plot_mae, width = 10, height = 8)

# 2. Wykres RMSE vs. N
plot_rmse <- ggplot(errors_df, aes(x = N, y = RMSE)) +
  geom_line(color = "#e74c3c", linewidth = 1) + geom_point(color = "#2c3e50", size = 2) +
  scale_x_log10(breaks = n_vec) + facet_wrap(~ Parametr, scales = "free_y", ncol = 2) + 
  labs(title = "RMSE vs. Wielkość Próby (N)", x = "Wielkość Próby (N) (skala logarytmiczna)",
       y = "RMSE (Pierwiastek ze Średniego Błędu Kwadratowego)") + theme_minimal()
ggsave("rmse_vs_n.png", plot = plot_rmse, width = 10, height = 8)

# 3. Wykres MAPE vs. N 
plot_mape <- ggplot(errors_df, aes(x = N, y = MAPE)) +
  geom_line(color = "#27ae60", linewidth = 1) + geom_point(color = "#2c3e50", size = 2) +
  scale_x_log10(breaks = n_vec) + facet_wrap(~ Parametr, scales = "free_y", ncol = 2) + 
  labs(title = "MAPE vs. Wielkość Próby (N)",
       subtitle = "Błąd wyrażony jako procent wartości teoretycznej",
       x = "Wielkość Próby (N) (skala logarytmiczna)",
       y = "MAPE (%)") + theme_minimal()

ggsave("mape_vs_n.png", plot = plot_mape, width = 10, height = 8)