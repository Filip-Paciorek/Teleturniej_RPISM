# PROJEKT 2 - TEST KORELACJI PEARSONA

set.seed(123)

alpha = 0.05
M = 1000
n_baza = 50

#1 Wielkosc proby (rozklad normalny)
n_lista = c(10, 20, 30, 50, 100, 200, 300)
rho_lista = c(0, 0.2, 0.4)

wyniki_n <- data.frame()
#przetestuj kazda kombinacje rho i n
for (rho in rho_lista) {
  for (n in n_lista) {
    #powtorz M razy losowanie prob z rozkladu norm. i zwroc tylko pvalue
    p_vals <- replicate(M, {
      x = rnorm(n)
      z = rnorm(n)
      y = rho * x + sqrt(1 - rho^2) * z
      cor.test(x, y, method = "pearson")$p.value
    })
    #ile % przypadkow test odrzucil h0
    odrzucenia = mean(p_vals < alpha)
    # dokleja wiersz do naszej tabelki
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