set.seed(123)

# Ustalenia wspólne
alpha <- 0.05   # poziom istotności
M <- 1000       # liczba powtórzeń symulacji
n <- 50         # wielkość próby

# Losowanie n par (x, y) o zadanej korelacji rho i odchyleniach sd_x, sd_y
losuj_pary <- function(n, rho, sd_x = 1, sd_y = 1) {
  z1 <- rnorm(n)
  z2 <- rnorm(n)
  x <- sd_x * z1
  y <- sd_y * (rho * z1 + sqrt(1 - rho^2) * z2)
  data.frame(x, y)
}

# Odsetek odrzuceń H0 dla różnych odchyleń standardowych zmiennej Y
odsetek_var <- function(rho, sd_y) {
  odrzucenia <- replicate(M, {
    d <- losuj_pary(n, rho, sd_x = 1, sd_y = sd_y)
    cor.test(d$x, d$y, method = "pearson")$p.value < alpha
  })
  mean(odrzucenia)
}

# Wpływ wariancji zmiennych (błąd I rodzaju i moc testu)
sd_wartosci <- c(0.1, 0.5, 1, 5, 10, 50, 100)
blad_I_var <- sapply(sd_wartosci, function(s) odsetek_var(0, s))
moc_var <- sapply(sd_wartosci, function(s) odsetek_var(0.35, s))

print(data.frame(sd_y = sd_wartosci, blad_I_rodzaju = blad_I_var, moc = moc_var))

plot(seq_along(sd_wartosci), moc_var, type = "b", pch = 17, col = "blue",
     ylim = c(0, 1), xaxt = "n",
     main = "Wariancja zmiennej Y a błąd I rodzaju i moc (n = 50)",
     xlab = "Odchylenie standardowe zmiennej Y (sd_y)", ylab = "Odsetek odrzuceń H0")
axis(1, at = seq_along(sd_wartosci), labels = sd_wartosci)
lines(seq_along(sd_wartosci), blad_I_var, type = "b", pch = 19, col = "red")
abline(h = alpha, col = "red", lty = 2)
legend("right", legend = c("Błąd I rodzaju (rho = 0)", "Moc (rho = 0.35)"),
       col = c("red", "blue"), pch = c(19, 17))

# Symulacja mocy testu Pearsona dla zależności nieliniowych
symuluj_nielin <- function(funkcja_y) {
  wyniki <- replicate(M, {
    x <- rnorm(n)
    y <- funkcja_y(x)
    test <- cor.test(x, y, method = "pearson")
    c(odrzucenie = as.numeric(test$p.value < alpha), r = unname(test$estimate))
  })
  c(odrzucenia = mean(wyniki["odrzucenie", ]), srednie_r = mean(wyniki["r", ]))
}

zaleznosci <- list(
  "Brak (H0)"      = function(x) rnorm(length(x)),
  "Liniowa 0.4x"   = function(x) 0.4 * x + rnorm(length(x)),
  "Kwadratowa x^2" = function(x) x^2 + rnorm(length(x), 0, 0.5),
  "Sinus sin(2x)"  = function(x) sin(2 * x) + rnorm(length(x), 0, 0.3),
  "Wykładnicza"    = function(x) exp(0.8 * x) + rnorm(length(x), 0, 0.5),
  "Sześcienna x^3" = function(x) x^3 + rnorm(length(x), 0, 0.5)
)

wyniki_nielin <- as.data.frame(t(sapply(zaleznosci, symuluj_nielin)))
print(round(wyniki_nielin, 3))

# Wykres słupkowy mocy dla różnych zależności
par(mar = c(7, 4, 4, 2))
bp <- barplot(wyniki_nielin$odrzucenia, names.arg = rownames(wyniki_nielin),
              las = 2, ylim = c(0, 1.1), col = "lightblue", border = "white",
              main = "Moc testu Pearsona dla zależności nieliniowych (n = 50)",
              ylab = "Odsetek odrzuceń H0")
abline(h = alpha, col = "red", lty = 2)
text(bp, wyniki_nielin$odrzucenia + 0.04, labels = round(wyniki_nielin$odrzucenia, 3), cex = 0.85)
par(mar = c(5, 4, 4, 2))

# Przykładowe wykresy rozrzutu z prostą regresji liniowej
set.seed(42)
x_przyk <- rnorm(n)
par(mfrow = c(2, 2))
for (nazwa in c("Liniowa 0.4x", "Kwadratowa x^2", "Sinus sin(2x)", "Wykładnicza")) {
  y_przyk <- zaleznosci[[nazwa]](x_przyk)
  plot(x_przyk, y_przyk, pch = 19, col = "steelblue", main = nazwa, xlab = "x", ylab = "y")
  abline(lm(y_przyk ~ x_przyk), col = "red", lwd = 2)
}
par(mfrow = c(1, 1))