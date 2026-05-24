# PROJEKT: WYNIKI UCZNIÓW NA EGZAMINACH

# 1. WCZYTANIE DANYCH 

# Wybierz plik StudentsPerformance.csv z dysku:
dane <- read.csv(file.choose())

# Szybki podgląd:
str(dane)
names(dane)

# 2. PRZYGOTOWANIE ZMIENNYCH 

dane$gender                      <- factor(dane$gender)
dane$race.ethnicity              <- factor(dane$race.ethnicity)
dane$parental.level.of.education <- factor(dane$parental.level.of.education)
dane$lunch                       <- factor(dane$lunch)
dane$test.preparation.course     <- factor(dane$test.preparation.course)

# 3. STATYSTYKI OPISOWE 

# Wyniki z matmy / czytania / pisania
summary(dane[, c("math.score", "reading.score", "writing.score")])

# Odchylenia standardowe 
sd(dane$math.score)
sd(dane$reading.score)
sd(dane$writing.score)

# Zmienne jakościowe – liczebności
table(dane$gender)
table(dane$parental.level.of.education)
table(dane$test.preparation.course)

# 4. PODSTAWOWE WYKRESY 

# Histogramy
hist(dane$math.score,    main = "Matematyka", xlab = "Wynik")
hist(dane$reading.score, main = "Czytanie",   xlab = "Wynik")
hist(dane$writing.score, main = "Pisanie",    xlab = "Wynik")

# Boxplot: matma vs płeć
boxplot(math.score ~ gender, data = dane,
        main = "Wynik z matematyki a płeć",
        xlab = "Płeć", ylab = "Wynik z matematyki")

# Boxplot: matma vs kurs przygotowawczy
boxplot(math.score ~ test.preparation.course, data = dane,
        main = "Matematyka a kurs przygotowawczy",
        xlab = "Kurs (none / completed)", ylab = "Wynik z matematyki")

# Wykres rozrzutu: matma vs czytanie
plot(dane$reading.score, dane$math.score,
     main = "Matematyka vs czytanie",
     xlab = "Wynik z czytania", ylab = "Wynik z matematyki")

# 5. PYTANIE 1: KURS A WYNIK Z MATMY (TEST t) 

# Średnie w grupach 
tapply(dane$math.score, dane$test.preparation.course, mean)
tapply(dane$math.score, dane$test.preparation.course, sd)

# Test t 
test_t <- t.test(math.score ~ test.preparation.course, data = dane)
test_t   # tu masz t, df, p-value

# 6. PYTANIE 2: WYKSZTAŁCENIE RODZICÓW A MATMA (ANOVA) 

# Średnie w grupach
tapply(dane$math.score, dane$parental.level.of.education, mean)

# Model ANOVA
model_aov <- aov(math.score ~ parental.level.of.education, data = dane)
summary(model_aov)   # F i p-value

# Test post-hoc Tukeya 
TukeyHSD(model_aov)

# 7. PYTANIE 3: ZWIĄZEK MATMA–CZYTANIE (KORELACJA + REGRESJA)

# Korelacja Pearsona
cor_test <- cor.test(dane$math.score, dane$reading.score)
cor_test   # współczynnik r i p-value

# Prosta regresja liniowa: math.score ~ reading.score
model_lm <- lm(math.score ~ reading.score, data = dane)
summary(model_lm)     # współczynnik, R^2, p-value

# Dorysowanie prostej regresji do wcześniejszego wykresu
abline(model_lm, col = "red", lwd = 2)



