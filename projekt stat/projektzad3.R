## ====== USTAWIENIA OGÓLNE ======
set.seed(123)
if (!requireNamespace("ggplot2", quietly = TRUE)) install.packages("ggplot2")
library(ggplot2)

alpha <- 0.05

## ====== GENERATORY BAZOWE (E[Z]=0, sd≈1) ======
gen_norm <- function(n) rnorm(n, 0, 1)                                # normalny
gen_unif <- function(n) runif(n, -sqrt(3), sqrt(3))                   # jednostajny (Var=1)
gen_skew <- function(n) (rchisq(n, df = 3) - 3) / sqrt(6)             # skośny, znormalizowany do sd=1

## ====== 1) KALIBRACJA POD H0: μ=0 (BŁĄD I RODZAJU) ======
rej_freq <- function(n = 30, reps = 10000, gen = gen_norm, alpha = 0.05) {
  mean(replicate(reps, {
    x <- gen(n)                         # E[X]=0
    t.test(x, mu = 0)$p.value < alpha   # odrzucenie H0?
  }))
}

n0 <- 30
rej_tab <- data.frame(
  rozklad = c("Normalny", "Jednostajny", "Skośny χ²-3 (znormalizowany)"),
  p_odrzucenia = c(
    rej_freq(n0, 10000, gen_norm, alpha),
    rej_freq(n0, 10000, gen_unif, alpha),
    rej_freq(n0, 10000, gen_skew, alpha)
  )
)
print(rej_tab)

## ====== 2) PRZESUWAMY ŚREDNIĄ: μ-SWEEP (MOC vs μ, statystyka t, p-value) ======
simulate_mu_sweep <- function(n = 30,
                              mu_seq = seq(-1.5, 1.5, by = 0.05),
                              reps = 5000,
                              alpha = 0.05,
                              base_gen = gen_norm,
                              known_sigma = 1,
                              label = "Normalny") {
  df <- n - 1
  tcrit <- qt(1 - alpha/2, df)
  out <- lapply(mu_seq, function(mu) {
    t_vals <- numeric(reps); p_vals <- numeric(reps); rej <- logical(reps)
    for (r in 1:reps) {
      x <- base_gen(n) + mu
      tt <- t.test(x, mu = 0)
      t_vals[r] <- unname(tt$statistic)
      p_vals[r] <- tt$p.value
      rej[r] <- (p_vals[r] < alpha)
    }
    emp_power <- mean(rej)
    # Teoria (nielokalny t):
    ncp <- mu * sqrt(n) / known_sigma
    theor_power <- 1 - (pt(tcrit, df = df, ncp = ncp) - pt(-tcrit, df = df, ncp = ncp))
    data.frame(
      typ = label, n = n, mu = mu,
      emp_power = emp_power, theor_power = theor_power,
      t_mean = mean(t_vals),
      t_q05  = as.numeric(quantile(t_vals, 0.05)),
      t_q95  = as.numeric(quantile(t_vals, 0.95)),
      p_med  = as.numeric(median(p_vals))
    )
  })
  do.call(rbind, out)
}

## Parametry i uruchomienie (μ-sweep, n=30)
n_mu   <- 30
mu_seq <- seq(-1.5, 1.5, by = 0.05)
res_mu_norm <- simulate_mu_sweep(n_mu, mu_seq, 5000, alpha, gen_norm, 1, "Normalny (σ=1)")
res_mu_unif <- simulate_mu_sweep(n_mu, mu_seq, 5000, alpha, gen_unif, 1, "Jednostajny (σ=1)")
res_mu_skew <- simulate_mu_sweep(n_mu, mu_seq, 5000, alpha, gen_skew, 1, "Skośny χ²-3 (sd=1)")

## ====== 3) ZMIENIAMY ODCHYLENIE: σ-SWEEP (stałe μ) ======
simulate_sigma_sweep <- function(n = 30,
                                 mu = 0.5,
                                 sigma_seq = seq(0.5, 3, by = 0.1),
                                 reps = 5000,
                                 alpha = 0.05,
                                 base_gen = gen_norm,
                                 label = "Normalny") {
  df <- n - 1
  tcrit <- qt(1 - alpha/2, df)
  out <- lapply(sigma_seq, function(sigma) {
    t_vals <- numeric(reps); p_vals <- numeric(reps); rej <- logical(reps)
    for (r in 1:reps) {
      z <- base_gen(n)          # sd=1
      x <- mu + sigma * z       # E[X]=mu, sd[X]=sigma
      tt <- t.test(x, mu = 0)
      t_vals[r] <- unname(tt$statistic)
      p_vals[r] <- tt$p.value
      rej[r] <- (p_vals[r] < alpha)
    }
    emp_power <- mean(rej)
    # Teoria (nielokalny t z δ = mu*sqrt(n)/sigma)
    ncp <- mu * sqrt(n) / sigma
    theor_power <- 1 - (pt(tcrit, df = df, ncp = ncp) - pt(-tcrit, df = df, ncp = ncp))
    data.frame(
      typ = label, n = n, mu = mu, sigma = sigma,
      emp_power = emp_power, theor_power = theor_power,
      t_mean = mean(t_vals),
      t_q05  = as.numeric(quantile(t_vals, 0.05)),
      t_q95  = as.numeric(quantile(t_vals, 0.95)),
      p_med  = as.numeric(median(p_vals))
    )
  })
  do.call(rbind, out)
}

## Parametry i uruchomienie (σ-sweep, n=30, μ=0.5)
n_sig   <- 30
mu_fix  <- 0.5
sig_seq <- seq(0.5, 3, by = 0.1)
res_sig_norm <- simulate_sigma_sweep(n_sig, mu_fix, sig_seq, 5000, alpha, gen_norm, "Normalny (sd=1)")
res_sig_unif <- simulate_sigma_sweep(n_sig, mu_fix, sig_seq, 5000, alpha, gen_unif, "Jednostajny (sd=1)")
res_sig_skew <- simulate_sigma_sweep(n_sig, mu_fix, sig_seq, 5000, alpha, gen_skew, "Skośny χ²-3 (sd=1)")

## ====== 4) ZAPIS WYKRESÓW I TABEL ======
out_dir <- file.path(getwd(), "plots")
dir.create(out_dir, showWarnings = FALSE)

### 4A. MU-SWEEP — wykresy
p_mu_norm_power <- ggplot(res_mu_norm, aes(mu, emp_power)) +
  geom_line(size = 1) +
  geom_line(aes(y = theor_power), linetype = 2) +
  labs(title = sprintf("Moc testu t vs μ (n=%d) — normalny", n_mu),
       x = expression(mu), y = "P(odrzucenia H[0])") + theme_minimal()

p_mu_norm_t <- ggplot(res_mu_norm, aes(mu, t_mean)) +
  geom_ribbon(aes(ymin = t_q05, ymax = t_q95), alpha = 0.2) +
  geom_line(size = 1) +
  labs(title = "Statystyka t: średnia i pasmo 5–95% vs μ (normalny)",
       x = expression(mu), y = "t") + theme_minimal()

p_mu_compare <- ggplot(rbind(res_mu_norm, res_mu_unif, res_mu_skew),
                       aes(mu, emp_power, color = typ)) +
  geom_line(size = 1) +
  labs(title = sprintf("Porównanie mocy: różne rozkłady (n=%d)", n_mu),
       x = expression(mu), y = "P(odrzucenia H[0])", color = "Rozkład") + theme_minimal()

p_mu_pval <- ggplot(res_mu_norm, aes(mu, p_med)) +
  geom_line(size = 1) +
  labs(title = "Mediana p-value vs μ (normalny)",
       x = expression(mu), y = "mediana p-value") + theme_minimal()

ggsave(file.path(out_dir, "mu_power_normal.png"),  p_mu_norm_power, width = 8, height = 5, dpi = 150)
ggsave(file.path(out_dir, "mu_t_band_normal.png"), p_mu_norm_t,      width = 8, height = 5, dpi = 150)
ggsave(file.path(out_dir, "mu_power_compare.png"), p_mu_compare,     width = 8, height = 5, dpi = 150)
ggsave(file.path(out_dir, "mu_pvalue_normal.png"), p_mu_pval,        width = 8, height = 5, dpi = 150)

### 4B. SIGMA-SWEEP — wykresy
p_sigma_all <- ggplot(rbind(res_sig_norm, res_sig_unif, res_sig_skew),
                      aes(sigma, emp_power, color = typ)) +
  geom_line(size = 1) +
  labs(title = sprintf("Moc testu t vs σ przy stałym μ=%.2f (n=%d)", mu_fix, n_sig),
       x = expression(sigma), y = "P(odrzucenia H[0])", color = "Rozkład") +
  theme_minimal()

p_sigma_norm_pow <- ggplot(res_sig_norm, aes(sigma)) +
  geom_line(aes(y = emp_power), size = 1) +
  geom_line(aes(y = theor_power), linetype = 2) +
  labs(title = "Normalny: moc empiryczna vs teoretyczna",
       x = expression(sigma), y = "P(odrzucenia H[0])") + theme_minimal()

p_sigma_norm_t <- ggplot(res_sig_norm, aes(sigma, t_mean)) +
  geom_ribbon(aes(ymin = t_q05, ymax = t_q95), alpha = 0.2) +
  geom_line(size = 1) +
  labs(title = "Normalny: statystyka t — średnia i pasmo 5–95% vs σ",
       x = expression(sigma), y = "t") + theme_minimal()

ggsave(file.path(out_dir, "sigma_power_all.png"),    p_sigma_all,      width = 8, height = 5, dpi = 150)
ggsave(file.path(out_dir, "sigma_power_normal.png"), p_sigma_norm_pow, width = 8, height = 5, dpi = 150)
ggsave(file.path(out_dir, "sigma_t_band_normal.png"),p_sigma_norm_t,   width = 8, height = 5, dpi = 150)

### 4C. Tabela kalibracji H0 — zapis
write.csv(rej_tab, file.path(out_dir, "h0_rejection_rates.csv"), row.names = FALSE)

### 4D. Podsumowanie ścieżek
cat("Zapisano do:\n", out_dir, "\n")
print(list.files(out_dir, full.names = TRUE))

