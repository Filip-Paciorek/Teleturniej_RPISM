set.seed(123)

# 1. Parametry rozkładów (ROBOCZO — proste średnie z proby_turniej.csv, po dostaniu estymacji od Osoby 1 podmień te 4 liczby)
p1 <- 0.67     # szansa poprawnej odpowiedzi w 1. rundzie (Bernoulli)
mu <- 2.84     # średni czas odpowiedzi jednej osoby [min]
sigma <- 1.29  # odchylenie standardowe czasu odpowiedzi [min]
p2 <- 0.45     # szansa poprawnej odpowiedzi w 2. rundzie (dwupunktowy)

liczba_odcinkow <- 1000
liczba_graczy <- 10
liczba_pytan <- 5
przerwa <- 1   # minuta przerwy po każdym uczestniku
prog <- 4      # minimum punktów, żeby przejść do 2. rundy

# 2. Jeden odcinek teleturnieju
symuluj_odcinek <- function() {
  # Runda 1: każdy uczestnik odpowiada na 5 pytań
  punkty <- rbinom(liczba_graczy, liczba_pytan, p1)
  czasy <- rnorm(liczba_graczy, mu, sigma)
  czasy <- round(pmin(pmax(czasy, 0), 5), 2)   # obcięcie do [0, 5] i zaokrąglenie
  czas <- sum(czasy) + liczba_graczy * przerwa

  # Runda 2: grają tylko osoby z co najmniej 4 punktami, dopóki zostało więcej niż 1
  pozostali <- sum(punkty >= prog)
  while (pozostali > 1) {
    czas <- czas + 1                 # każde pytanie trwa 1 minutę
    if (rbinom(1, 1, p2) == 0) {     # zła odpowiedź - uczestnik odpada
      pozostali <- pozostali - 1
    }
  }
  czas
}

# 3. Symulacja 1000 odcinków
czas_turnieju <- replicate(liczba_odcinkow, symuluj_odcinek())

# 4. Zapis wyników (plik dla Osoby 3) i krótkie podsumowanie
write.csv(data.frame(czas_turnieju), "wyniki_symulacji.csv", row.names = FALSE)

print(summary(czas_turnieju))
cat("Odchylenie standardowe:", round(sd(czas_turnieju), 2), "\n")

hist(czas_turnieju, breaks = 30, col = "lightblue", border = "white",
     main = "Czas trwania turnieju - 1000 symulacji", xlab = "Czas turnieju")
