set.seed(123)

# 1. Wczytanie próby empirycznej od prowadzącej
proba_df <- read.csv("proby_turniej.csv")
proba <- proba_df$czas_turnieju

# 2. Wyniki symulacji (ROBOCZO — po dostaniu pliku od Osoby 2 zamień na drugą linijkę)
symulacja <- rnorm(1000, mean = 48, sd = 6)
# symulacja <- read.csv("wyniki_symulacji.csv")$czas_turnieju

# 3. Przedziały ufności (95% PU dla średniej)
pu_sym <- t.test(symulacja, conf.level = 0.95)$conf.int
pu_proba <- t.test(proba, conf.level = 0.95)$conf.int

cat("95% PU średniej (symulacja):", round(pu_sym, 2), "\n")
cat("95% PU średniej (próba):    ", round(pu_proba, 2), "\n\n")

# 4. Badanie normalności wyników symulacji
print(shapiro.test(symulacja))

par(mfrow = c(1, 2))
hist(symulacja, probability = TRUE, col = "lightblue", border = "white",
     main = "Histogram wyników symulacji", xlab = "Czas turnieju")
curve(dnorm(x, mean = mean(symulacja), sd = sd(symulacja)),
      add = TRUE, col = "red", lwd = 2)

qqnorm(symulacja, main = "Wykres Q-Q (symulacja)")
qqline(symulacja, col = "red", lwd = 2)
par(mfrow = c(1, 1))

# 5. Porównanie symulacji z próbą (tabela statystyk + testy)
porownanie <- data.frame(
  Zrodlo = c("Próba (n=20)", "Symulacja (n=1000)"),
  Srednia = c(mean(proba), mean(symulacja)),
  Mediana = c(median(proba), median(symulacja)),
  SD = c(sd(proba), sd(symulacja)),
  Min = c(min(proba), min(symulacja)),
  Max = c(max(proba), max(symulacja))
)
print(porownanie)

# Testy porównawcze (średnie i rozkłady)
print(t.test(proba, symulacja))
print(wilcox.test(proba, symulacja))
print(ks.test(proba, symulacja))

# Wykres porównawczy (boxplot)
boxplot(proba, symulacja,
        names = c("Próba (n=20)", "Symulacja (n=1000)"),
        col = c("lightgreen", "lightblue"),
        main = "Porównanie czasu turnieju: próba vs symulacja",
        ylab = "Czas turnieju")