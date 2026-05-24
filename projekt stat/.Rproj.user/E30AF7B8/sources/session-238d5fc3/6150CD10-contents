# Instalacja pakietu dla dużych testów normalności (jeśli potrzebne)
# install.packages("nortest") 
library(nortest)

# --- A. Przygotowanie Danych ---
# Zakładamy, że ramka danych clt_cactus_data została wygenerowana w poprzednim kroku.

# Wybieramy skrajne przypadki do porównania:
# 1. Oryginalny rozkład (m=1, silnie skośny)
sample_m1 <- clt_cactus_data[clt_cactus_data$m_val == 1, "Mean_Sample"]

# 2. Rozkład zbliżony do normalnego (m=30)
sample_m30 <- clt_cactus_data[clt_cactus_data$m_val == 30, "Mean_Sample"]
S
# --- B. Przeprowadzenie Testów ---

# Test 1: m=1 (Oryginalny Rozkład Geometryczny)
cat("----------------------------------\n")
cat("TEST NORMALNOŚCI DLA M = 1 (Oryginał):\n")
# Oczekiwany wynik: odrzucenie hipotezy zerowej o normalności (p-value bardzo małe)
test_m1 <- ad.test(sample_m1)
print(test_m1)

cat("\n----------------------------------\n")

# Test 2: m=30 (Rozkład średniej, zgodnie z CLT)
cat("TEST NORMALNOŚCI DLA M = 30 (Po CLT):\n")
# Oczekiwany wynik: brak podstaw do odrzucenia hipotezy zerowej o normalności (p-value duże)
test_m30 <- ad.test(sample_m30)
print(test_m30)
cat("----------------------------------\n")