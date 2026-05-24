library(ggplot2)

# --- A. Parametry Symulacji CLT ---

# Parametr sukcesu dla rozkładu geometrycznego
p_cactus <- 1/25  
N <- 10000 # Liczba replikacji (ile razy obliczamy średnią, aby uzyskać gładki rozkład)
m_vec <- c(1, 2, 5, 10, 30) # Liczby uśrednianych zmiennych (m)

# Funkcja losująca dla kaktusa (liczba prób = porażki + 1)
rgeom_cactus <- function(n, p) {
  return(rgeom(n, p) + 1)
}

clt_cactus_data <- data.frame() # Inicjalizacja pustej ramki danych

# --- B. Pętla Symulacyjna CLT ---

for (m in m_vec) {
  means <- numeric(N)
  
  for (i in 1:N) {
    # Wylosowanie m czasów wzrostu kaktusa (prób)
    x <- rgeom_cactus(m, p_cactus) 
    # Zapisanie ŚREDNIEJ z tych m prób
    means[i] <- mean(x) 
  }
  
  # Zapisanie wyników
  current_clt_data <- data.frame(
    m_val = factor(m), # Użycie jako czynnik dla wykresu
    Mean_Sample = means
  )
  clt_cactus_data <- rbind(clt_cactus_data, current_clt_data)
}

# --- C. Wizualizacja Wyników CLT ---

# Wykres gęstości pokazujący konwergencję do rozkładu normalnego
plot_clt <- ggplot(clt_cactus_data, aes(x = Mean_Sample)) +
  # Estymowana gęstość
  geom_density(fill = "#2ecc71", alpha = 0.6, color = "#2c3e50") +
  # Podział na panele według m (facet_wrap), z niezależnymi skalami X
  facet_wrap(~ m_val, scales = "free_x", ncol = 2) + 
  labs(title = "Centralne Twierdzenie Graniczne (CLT) dla Czasu Wzrostu Kaktusa",
       subtitle = "Rozkład średniej 'm' niezależnych czasów wzrostu (Rozkład Geometryczny) staje się normalny.",
       x = "Średnia Czasu Wzrostu (liczba interwałów 25.6s)",
       y = "Estymowana Gęstość") +
  theme_minimal(base_size = 12) +
  theme(strip.text = element_text(face = "bold"))

# Zapisanie wykresu
ggsave("clt_convergence.png", plot = plot_clt, width = 10, height = 8)

print("Wykres Centralnego Twierdzenia Granicznego został zapisany jako 'clt_convergence.png'.")