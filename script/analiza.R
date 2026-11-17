library(ggplot2)
library(reshape2)
library(psych)
library(stats)
library(factoextra)
library(MASS)
library(readxl)

dane <- read_excel("data/data.xlsx")
View(dane)

summary(dane)

str(dane)
dane$Age <- as.numeric(dane$Age)
dane$Max_BPM <- as.numeric(dane$Max_BPM)
dane$Avg_BPM <- as.numeric(dane$Avg_BPM)
dane$Resting_BPM <- as.numeric(dane$Resting_BPM)
dane$Workout_Frequency..days.week. <- as.numeric(dane$Workout_Frequency..days.week.)
dane$Experience_Level <- as.numeric(dane$Experience_Level)
# usunięcie kolumny "Gender"
dane <- dane[,-2]
# usunięcie kolumny "Workout_Type"
dane <- dane[,-9]
str(dane)
View(dane)

# Grupa 1: 6 wykresów
par(mfrow = c(2, 3))  # Układ: 2 wiersze x 3 kolumny

# Histogram 1: Age
hist(dane$Age, 
     main = "Age", 
     xlab = "Age", 
     col = "lightblue", 
     border = "black")

# Histogram 2: Weight
hist(dane$Weight..kg., 
     main = "Weight", 
     xlab = "kg", 
     col = "lightblue", 
     border = "black")

# Histogram 3: Height
hist(dane$Height..m., 
     main = "Height", 
     xlab = "m", 
     col = "lightblue", 
     border = "black")

# Histogram 4: Max BPM
hist(dane$Max_BPM, 
     main = "Max BPM", 
     xlab = "Max BPM", 
     col = "lightblue", 
     border = "black")

# Histogram 5: Avg BPM
hist(dane$Avg_BPM, 
     main = "Average BPM", 
     xlab = "Average BPM", 
     col = "lightblue", 
     border = "black")

# Histogram 6: Resting BPM
hist(dane$Resting_BPM, 
     main = "Resting BPM", 
     xlab = "Resting BPM", 
     col = "lightblue", 
     border = "black")

# Grupa 2: Kolejne 6 wykresów
par(mfrow = c(2, 3))  # Ponownie 2 wiersze x 3 kolumny

# Histogram 7: Session Duration
hist(dane$Session_Duration..hours., 
     main = "Session Duration", 
     xlab = "Hours", 
     col = "lightblue", 
     border = "black")

# Histogram 8: Calories Burned
hist(dane$Calories_Burned, 
     main = "Calories Burned", 
     xlab = "Calories", 
     col = "lightblue", 
     border = "black")

# Histogram 9: Fat Percentage
hist(dane$Fat_Percentage, 
     main = "Fat Percentage", 
     xlab = "Percentage (%)", 
     col = "lightblue", 
     border = "black")

# Histogram 10: Water Intake
hist(dane$Water_Intake..liters., 
     main = "Water Intake", 
     xlab = "Liters", 
     col = "lightblue", 
     border = "black")

# Histogram 11: Workout Frequency
hist(dane$Workout_Frequency..days.week., 
     breaks = seq(1.5, 5.5, by = 1), 
     main = "Workout Frequency", 
     xlab = "Days/week", 
     col = "lightblue", 
     border = "black")

# Histogram 12: Experience Level
hist(dane$Experience_Level, 
     breaks = seq(0.5, 3.5, by = 1), 
     main = "Experience Level", 
     xlab = "Level", 
     col = "lightblue", 
     border = "black")

hist(dane$BMI,
     main = "BMI",
     xlab = "BMI",
     col = "lightblue",
     border = "black")

## Badanie założeń do PCA:


# wszystkie zmienne mają rozkład normalny przy przyjętym poziomie istotności alpha = 0,05

is.na(dane) # nie ma braków danych

# wartości odstające:
# Funkcja do zamiany wartości odstających na średnią
replace_outliers_with_mean <- function(column) {
  # Znalezienie wartości odstających za pomocą boxplot.stats
  stats <- boxplot.stats(column)$out
  
  # Obliczenie średniej bez wartości odstających
  mean_value <- mean(column[!column %in% stats], na.rm = TRUE)
  
  # Zamiana wartości odstających na średnią
  column[column %in% stats] <- mean_value
  return(column)
}

# Sprawdzenie struktury danych
str(dane)

# Wybór tylko kolumn numerycznych (pomijamy kolumnę z nazwą gracza lub inną tekstową)
numeric_columns <- names(dane)[sapply(dane, is.numeric)]

# Zamiana wartości odstających na średnią w każdej kolumnie numerycznej
dane[numeric_columns] <- lapply(dane[numeric_columns], replace_outliers_with_mean)

# Sprawdzenie wynikowego zbioru danych
print(dane)

# Grupa 1: 6 wykresów
par(mfrow = c(2, 3))  # Układ: 2 wiersze x 3 kolumny
# Wykresy pudełkowe po zamianie wartości odstających na średnią
boxplot(dane$Age, main = "Boxplot Age")
boxplot(dane$Weight..kg., main = "Boxplot Weight (kg)")
boxplot(dane$Height..m., main = "Boxplot Height (m)")
boxplot(dane$Max_BPM, main = "Boxplot Max BPM")
boxplot(dane$Avg_BPM, main = "Boxplot Avg BPM")
boxplot(dane$Resting_BPM, main = "Boxplot Resting BPM")

# Grupa 2: Kolejne 6 wykresów
par(mfrow = c(2, 3))  # Ponownie 2 wiersze x 3 kolumny
boxplot(dane$Session_Duration..hours., main = "Boxplot Session Duration")
boxplot(dane$Calories_Burned, main = "Boxplot Calories Burned")
boxplot(dane$Fat_Percentage, main = "Boxplot Fat Percentage")
boxplot(dane$Water_Intake..liters., main = "Boxplot Water Intake")
boxplot(dane$Workout_Frequency..days.week., main = "Boxplot Workout Frequency")
boxplot(dane$Experience_Level, main = "Boxplot Experience Level")

boxplot(dane$BMI, main = "Boxplot BMI")

# Zestandaryzowanie zmiennych
dane_standardized <- scale(dane[numeric_columns])

# Zamiana oryginalnych danych na dane zestandaryzowane
dane[numeric_columns] <- dane_standardized

# Sprawdzenie struktury danych po standardyzacji
str(dane)

# Obliczenie macierzy korelacji między zmiennymi
cor_variables <- cor(dane, use = "complete.obs")

# Wyświetlenie macierzy korelacji
print("Macierz korelacji między zmiennymi:")
print(cor_variables)

# Wizualizacja korelacji jako heatmapy

# Przekształcenie macierzy korelacji w długi format (do ggplot)
#cor_melt <- melt(cor_variables)

# Tworzenie heatmapy
#ggplot(cor_melt, aes(Var1, Var2, fill = value)) +
  #geom_tile(color = "white") +
  #scale_fill_gradient2(low = "darkblue", mid = "blue", high = "lightblue", midpoint = 0) +
  #theme_minimal() +
  #theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  #labs(title = "Heatmapa korelacji między zmiennymi",
       #x = "Zmienne", y = "Zmienne", fill = "Korelacja")

## Test Barletta - sprawdza, czy macierz korelacji jest dostatecznie różna od l(n)

# Wybór tylko kolumn numerycznych
numeric_columns <- names(dane)[sapply(dane, is.numeric)]
dane_num <- dane[, numeric_columns]

# Test Bartletta na macierzy korelacji
bartlett_test <- cortest.bartlett(cor(dane))

# Wyniki testu
print("Wyniki testu Barletta:")
print(bartlett_test) 
# Hipoteza H0 zostaje odrzucona, istnieją znaczące korelacje między zmiennymi, można przeprowadzić PCA

## Współczynnik KMO - ocenia adekwatność macierzy korelacji
KMO_wyniki <- KMO(cor(dane))
KMO_wyniki
# Overall MSA > 0.5
# Usuwam zmienne o niskim MSA (< 0.5)

dane_filtered <- dane[, c("Max_BPM", "Resting_BPM", "Session_Duration..hours.", "Calories_Burned", "Fat_Percentage", "Water_Intake..liters.", "Workout_Frequency..days.week.", "Experience_Level")]
KMO_filtered <- KMO(cor(dane_filtered))
print(KMO_filtered)


## Wyznaczanie składowych głównych za pomocą funkcji:

# prcomp
PCA_wyniki <- prcomp(dane_filtered, scale = F)
print(PCA_wyniki)
PCA_wyniki$sdev^2
# Wyświetlenie przekształconych danych:
PCA_wyniki$x
# Część wariancji wyjaśniana przez poszczególne składowe:
summary(PCA_wyniki)
# Wybieram trzy składowe główne (sumarycznie wyjaśniają około 74% wariancji)

var <- get_pca_var(PCA_wyniki)
var

# Coordinates
head(var$coord)
# Cos2: quality on the factore map
head(var$cos2)
# Contributions to the principal components
head(var$contrib)

fviz_pca_var(PCA_wyniki, col.var = "black")

library(corrplot)
corrplot(var$cos2, is.corr=FALSE)

# Color by cos2 values: quality on the factor map
fviz_pca_var(PCA_wyniki, col.var = "cos2",
             gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"), 
             repel = TRUE # Avoid text overlapping
)

PCA_wyniki$sdev^2/sum(PCA_wyniki$sdev^2)

# Wykres - część wariancji wyjaśniana przez poszczególne składowe:
fviz_eig(PCA_wyniki, addlabels = T)

# Analiza udziałów poszczególnych zmiennych w składowych głównych - wektory własne:
PCA_wyniki$rotation
# Wykresy udziałów:
fviz_contrib(PCA_wyniki, choice = "var", axes=1)
fviz_contrib(PCA_wyniki, choice = "var", axes=2)
#fviz_contrib(PCA_wyniki, choice = "var", axes=3)
#fviz_contrib(PCA_wyniki, choice = "var", axes=4)
#fviz_contrib(PCA_wyniki, choice = "var", axes=5)
#fviz_contrib(PCA_wyniki, choice = "var", axes=6)
#fviz_contrib(PCA_wyniki, choice = "var", axes=7)
#fviz_contrib(PCA_wyniki, choice = "var", axes=8)
fviz_contrib(PCA_wyniki, choice = "var", axes=1:2)

# Ładunki czynnikowe:
cor(dane_filtered, PCA_wyniki$x[,1:2])
# Wykres ładunków czynnikowych:
fviz_pca_var(PCA_wyniki)

fviz_pca_var(PCA_wyniki,
             col.var = "contrib", # Color by contributions to the PC
             gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
             repel = TRUE     # Avoid text overlapping
)

# Zasób zmienności wspólnej:
cor(dane_filtered, PCA_wyniki$x[,1:2])^2
# Wykres biplot
biplot(PCA_wyniki, scale=0)


