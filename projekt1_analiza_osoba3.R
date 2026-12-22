set.seed(123)

# Wczytanie próby empirycznej i wyników symulacji
proba <- read.csv("proby_turniej.csv")$czas_turnieju
symulacja <- read.csv("wyniki_symulacji.csv")$czas_turnieju

# 95% przedziały ufności dla średniej
pu_sym <- t.test(symulacja, conf.level = 0.95)$conf.int
pu_proba <- t.test(proba, conf.level = 0.95)$conf.int

cat("95% PU średniej (symulacja):", round(pu_sym, 2), "\n")
cat("95% PU średniej (próba):    ", round(pu_proba, 2), "\n\n")

# Badanie normalności wyników symulacji
print(shapiro.test(symulacja))

par(mfrow = c(1, 2))
hist(symulacja, breaks = 30, probability = TRUE, col = "lightblue", border = "white",
     main = "Histogram wyników symulacji", xlab = "Czas turnieju", ylab = "Gęstość")
curve(dnorm(x, mean = mean(symulacja), sd = sd(symulacja)),
      add = TRUE, col = "red", lwd = 2)

qqnorm(symulacja, main = "Wykres Q-Q (symulacja)")
qqline(symulacja, col = "red", lwd = 2)
par(mfrow = c(1, 1))

# Zestawienie podstawowych statystyk
porownanie <- data.frame(
  Zrodlo = c("Próba (n = 20)", "Symulacja (n = 1000)"),
  Srednia = round(c(mean(proba), mean(symulacja)), 2),
  Mediana = round(c(median(proba), median(symulacja)), 2),
  SD = round(c(sd(proba), sd(symulacja)), 2),
  Min = round(c(min(proba), min(symulacja)), 2),
  Max = round(c(max(proba), max(symulacja)), 2)
)
print(porownanie)

# Testy porównawcze próby z symulacją
print(t.test(proba, symulacja))
print(wilcox.test(proba, symulacja))
print(ks.test(proba, symulacja))

# Porównanie rozkładów na wykresie pudełkowym
boxplot(proba, symulacja,
        names = c("Próba (n = 20)", "Symulacja (n = 1000)"),
        col = c("lightgreen", "lightblue"),
        main = "Porównanie czasu turnieju: próba vs symulacja",
        ylab = "Czas turnieju")