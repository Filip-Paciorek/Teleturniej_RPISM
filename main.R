library(tidyverse)

# tworzy folder "plots"
dir.create("plots", showWarnings = FALSE)

# PROJEKT 1 - TELETURNIEJ

# wczytanie 
dane = read.csv("proby_turniej.csv")
glimpse(dane)

# nazwy kolumn
punkty = na.omit(dane$liczba_punktow)
czas = na.omit(dane$czas_odpowiedzi)
runda2 = na.omit(dane$odp_druga_runda)

#1 Runda 1 - liczba punktow (Bernoulli, dwumianowy)
#         n         p (0,2 dla kazdego)
p1 = mean(punkty) / 5
p1
# dbinom to rozklad bernoulliego ()
df_pkt <- data.frame(
  k = 0:5,
  prob = dbinom(0:5, size = 5, prob = p1)
)
#rysujemy wykres kolumnowy uzywajac ggplot
p <- ggplot(df_pkt, aes(x = k, y = prob)) +
  geom_col(width = 0.5, fill = "steelblue") +
  labs(title = "Funkcja prawdopodobienstwa - punkty (runda 1)", x = "Liczba punktow", y = "P(X = k)")
ggsave("plots/p1_punkty_prob.png", plot = p, width = 7, height = 5)

#pbinom to rozklad bernoulliego, ale juz jako dystrybuanta
df_pkt_cdf <- data.frame(
  k = c(-1, 0:5, 6),
  dystr = c(0, pbinom(0:5, size = 5, prob = p1), 1)
)

#rysujemy wykres schodkowy dla naszej dystrybuanty prawdopodobienstwa ilosci zdobytych punktow
p <- ggplot(df_pkt_cdf, aes(x = k, y = dystr)) +
  geom_step(color = "steelblue", linewidth = 1) +
  labs(title = "Dystrybuanta - punkty (runda 1)", x = "Liczba punktow", y = "F(x)")
ggsave("plots/p1_punkty_dystr.png", plot = p, width = 7, height = 5)

#2 Runda 1 - czas odpowiedzi (normalny ograniczony do [0, 5])
mu_est = mean(czas)
sd_est = sd(czas)
mu_est
sd_est

# unormowanie do przedzialu [0, 5] zeby pole pod gestoscia bylo rowne 1
p_przedzial = pnorm(5, mean = mu_est, sd = sd_est) - pnorm(0, mean = mu_est, sd = sd_est)

#tworzymy strukture pod wykres
x_grid = seq(0, 5, length.out = 300)

#tworzymy dataframe potrzebny zarowno dla wykresy rozkladu jak i gestosci dla czasu odpowiedzi
df_czas <- data.frame(
  x = x_grid,
  gestosc = dnorm(x_grid, mean = mu_est, sd = sd_est) / p_przedzial,
  dystr = (pnorm(x_grid, mean = mu_est, sd = sd_est) - pnorm(0, mean = mu_est, sd = sd_est)) / p_przedzial
)
#tworzymy wykres rozkladu czasu odpowiedzi
p <- ggplot(df_czas, aes(x = x, y = gestosc)) +
  geom_line(color = "darkgreen", linewidth = 1) +
  labs(title = "Gestosc prawdopodobienstwa - czas odpowiedzi", x = "Czas (min)", y = "f(x)")
ggsave("plots/p1_czas_gestosc.png", plot = p, width = 7, height = 5)
#tworzymy wykres dystrybucji czasu odpowiedzi
p <- ggplot(df_czas, aes(x = x, y = dystr)) +
  geom_line(color = "darkgreen", linewidth = 1) +
  labs(title = "Dystrybuanta - czas odpowiedzi", x = "Czas (min)", y = "F(x)")
ggsave("plots/p1_czas_dystr.png", plot = p, width = 7, height = 5)

#3 Runda 2 - pytanie (rozklad dwupunktowy 0/1)
p2 = mean(runda2)
p2
#tworzymy dataframe dla rozkladu dwupunktowego
df_r2 <- data.frame(
  k = c(0, 1),
  prob = dbinom(c(0, 1), size = 1, prob = p2)
)
#rysujemy wykres kolumnowy
p <- ggplot(df_r2, aes(x = factor(k), y = prob)) +
  geom_col(width = 0.4, fill = "darkorange") +
  labs(title = "Funkcja prawdopodobienstwa - runda 2", x = "Odpowiedz (0 = zla, 1 = dobra)", y = "P(X = k)")
ggsave("plots/p1_runda2_prob.png", plot = p, width = 7, height = 5)
#tworzymy dataframe dla rozkladu dwupunktowego pod wykres dystrubanty
df_r2_cdf <- data.frame(
  k = c(-1, 0, 1, 2),
  dystr = c(0, pbinom(c(0, 1), size = 1, prob = p2), 1)
)

#tworzymy wykres dystrybuanty
p <- ggplot(df_r2_cdf, aes(x = k, y = dystr)) +
  geom_step(color = "darkorange", linewidth = 1) +
  labs(title = "Dystrybuanta - runda 2", x = "Odpowiedz", y = "F(x)")
ggsave("plots/p1_runda2_dystr.png", plot = p, width = 7, height = 5)

# (Liczby do części Tymka)
c(p1 = p1, mu = mu_est, sd = sd_est, p2 = p2)



# PROJEKT 2 - TEST KORELACJI PEARSONA

set.seed(123)

alpha = 0.05
M = 1000
n_baza = 50

#1 Wielkosc proby (rozklad normalny)
n_lista = c(10, 20, 30, 50, 100, 200, 300)
rho_lista = c(0, 0.2, 0.4)

wyniki_n <- data.frame()

for (rho in rho_lista) {
  for (n in n_lista) {
    p_vals <- replicate(M, {
      x = rnorm(n)
      z = rnorm(n)
      y = rho * x + sqrt(1 - rho^2) * z
      cor.test(x, y, method = "pearson")$p.value
    })
    
    odrzucenia = mean(p_vals < alpha)
    
    wyniki_n <- rbind(wyniki_n, data.frame(
      n = n,
      rho = rho,
      odsetek_odrzucen = odrzucenia
    ))
  }
}

wyniki_n

# blad I rodzaju
p <- wyniki_n %>%
  filter(rho == 0) %>%
  ggplot(aes(x = n, y = odsetek_odrzucen)) +
  geom_line(color = "steelblue", linewidth = 1) +
  geom_point(color = "steelblue", size = 2) +
  geom_hline(yintercept = alpha, linetype = "dashed", color = "red") +
  ylim(0, 0.15) +
  labs(title = "Blad I rodzaju a wielkosc proby (rho = 0)", x = "Wielkosc proby (n)", y = "Odsetek odrzucen H0")
ggsave("plots/p2_proba_blad1.png", plot = p, width = 7, height = 5)

# moc testu
p <- wyniki_n %>%
  filter(rho > 0) %>%
  ggplot(aes(x = n, y = odsetek_odrzucen, color = factor(rho))) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  ylim(0, 1) +
  labs(title = "Moc testu a wielkosc proby", x = "Wielkosc proby (n)", y = "Moc testu", color = "Prawdziwe rho")
ggsave("plots/p2_proba_moc.png", plot = p, width = 7, height = 5)

#2 Rozklady zmiennych (dla bazowego n = 50)
losuj_std = function(n, typ) {
  if (typ == "normalny") {
    return(rnorm(n, 0, 1))
  } else if (typ == "jednostajny") {
    return((runif(n, 0, 1) - 0.5) / sqrt(1 / 12))
  } else if (typ == "wykladniczy") {
    return(rexp(n, rate = 1) - 1)
  } else if (typ == "lognormalny") {
    sr = exp(0.5)
    odch = sqrt((exp(1) - 1) * exp(1))
    return((rlnorm(n, 0, 1) - sr) / odch)
  } else if (typ == "t_df3") {
    return(rt(n, df = 3) / sqrt(3))
  }
}

rozklady = c("normalny", "jednostajny", "wykladniczy", "lognormalny", "t_df3")
rho_rozkl = c(0, 0.3)

wyniki_rozkl <- data.frame()

for (typ in rozklady) {
  for (rho in rho_rozkl) {
    p_vals <- replicate(M, {
      x = losuj_std(n_baza, typ)
      z = losuj_std(n_baza, typ)
      y = rho * x + sqrt(1 - rho^2) * z
      cor.test(x, y, method = "pearson")$p.value
    })
    
    wyniki_rozkl <- rbind(wyniki_rozkl, data.frame(
      rozklad = typ,
      rho = rho,
      odsetek_odrzucen = mean(p_vals < alpha)
    ))
  }
}

wyniki_rozkl

# blad I rodzaju
p <- wyniki_rozkl %>%
  filter(rho == 0) %>%
  ggplot(aes(x = rozklad, y = odsetek_odrzucen)) +
  geom_col(width = 0.5, fill = "steelblue") +
  geom_hline(yintercept = alpha, linetype = "dashed", color = "red") +
  ylim(0, 0.15) +
  labs(title = "Blad I rodzaju a rozklad zmiennych (n = 50, rho = 0)", x = "Rozklad", y = "Odsetek odrzucen H0")
ggsave("plots/p2_rozklad_blad1.png", plot = p, width = 7, height = 5)

# moc testu
p <- wyniki_rozkl %>%
  filter(rho == 0.3) %>%
  ggplot(aes(x = rozklad, y = odsetek_odrzucen)) +
  geom_col(width = 0.5, fill = "darkgreen") +
  ylim(0, 1) +
  labs(title = "Moc testu a rozklad zmiennych (n = 50, rho = 0.3)", x = "Rozklad", y = "Moc testu")
ggsave("plots/p2_rozklad_moc.png", plot = p, width = 7, height = 5)
