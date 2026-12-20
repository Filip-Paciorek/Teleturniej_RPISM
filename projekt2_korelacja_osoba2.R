set.seed(123)

# 1. Ustalenia wspólne
alpha <- 0.05   # poziom istotności
M <- 1000       # liczba powtórzeń symulacji
n <- 50         # wielkość próby

# 2. Funkcje pomocnicze
# Losuje n par (x, y) z rozkładu normalnego o korelacji rho
losuj_pary <- function(n, rho) {
  x <- rnorm(n)
  y <- rho * x + sqrt(1 - rho^2) * rnorm(n)
  data.frame(x, y)
}

# Odsetek odrzuceń H0 (rho = 0) w M powtórzeniach.
# Przy prawdziwym rho = 0 to błąd I rodzaju, przy rho != 0 to moc testu.
odsetek_odrzucen <- function(rho, liczba_odstajacych = 0, odstajaca = c(5, 5)) {
  odrzucenia <- replicate(M, {
    d <- losuj_pary(n, rho)
    if (liczba_odstajacych > 0) {
      # podmieniamy kilka pierwszych obserwacji na punkt odstający
      d[1:liczba_odstajacych, ] <- matrix(odstajaca, liczba_odstajacych, 2, byrow = TRUE)
    }
    cor.test(d$x, d$y, method = "pearson")$p.value < alpha
  })
  mean(odrzucenia)
}

# 3. Wielkość faktycznego efektu
rho_wartosci <- seq(0, 0.6, by = 0.05)
wyniki_efekt <- sapply(rho_wartosci, odsetek_odrzucen)
print(data.frame(rho = rho_wartosci, odrzucenia = wyniki_efekt))

plot(rho_wartosci, wyniki_efekt, type = "b", pch = 19, ylim = c(0, 1),
     main = "Wielkość efektu a moc testu (n = 50)",
     xlab = "Prawdziwa korelacja rho", ylab = "Odsetek odrzuceń H0")
abline(h = alpha, col = "red", lty = 2)   # poziom alfa
abline(h = 0.8, col = "gray", lty = 3)    # umowna dobra moc 80%

# 4. Wartości odstające
liczba_odst <- 0:5

# H0 prawdziwa (rho = 0), odstające w punkcie (5, 5)
blad_I <- sapply(liczba_odst, function(k) odsetek_odrzucen(0, k, c(5, 5)))

# H0 fałszywa (rho = 0.4), odstające w punkcie (5, 0) - duże x, przeciętne y
moc <- sapply(liczba_odst, function(k) odsetek_odrzucen(0.4, k, c(5, 0)))

print(data.frame(odstajace = liczba_odst, blad_I_rodzaju = blad_I, moc = moc))

plot(liczba_odst, blad_I, type = "b", pch = 19, col = "red", ylim = c(0, 1),
     main = "Wartości odstające a błąd I rodzaju i moc (n = 50)",
     xlab = "Liczba wartości odstających", ylab = "Odsetek odrzuceń H0")
lines(liczba_odst, moc, type = "b", pch = 17, col = "blue")
abline(h = alpha, col = "red", lty = 2)
legend("right", legend = c("Błąd I rodzaju (rho = 0)", "Moc (rho = 0.4)"),
       col = c("red", "blue"), pch = c(19, 17))
