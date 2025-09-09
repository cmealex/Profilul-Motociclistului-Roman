# Instalarea pachetelor necesare
install.packages(c("tidyverse", "psych", "ggplot2", "rstatix", "pwr", "mediation"))

# Încărcarea bibliotecilor
library(tidyverse)
library(psych)
library(ggplot2)
library(rstatix)
library(pwr)
library(mediation)

# Importarea datelor
data <- read.csv("date_motociclisti.csv", header = TRUE, sep = ",", fileEncoding = "UTF-8")

# Afișarea primelor rânduri pentru verificare
head(data)

# Verificarea valorilor lipsă
summary(data)

# Eliminarea valorilor lipsă (dacă există)
#data <- na.omit(data)

colnames(data) <- c(
  "timestamp", "consimtamant", "nume_alias", "contact", "varsta", "sex",
  "nivel_edu", "ocupatie", "statut_marital", "conduce_masina", "model_initial",
  "tip_moto_actual", "conduce_moto", "motiv_conducere", "capacitate_cc", "cai_putere",
  "inspiratie_moto", "accidente_majore", "nr_accidente_majore", "incidente_minore",
  "nr_incidente_minore", "amenzi", "nr_amenzi", "viteza_max", "viteza_max_pasager",
  "km_total", "ani_permis_A", "ani_condus_moto", "copii", "oprit_dupa_copii",
  "echipament_tot", "frecventa_sezon", "uscatura_gura", "dificultate_respiratie",
  "tremurat", "ingrijorare_panica", "simt_panca", "activitate_inima", "speriat_fara_motiv",
  "link_teste", "col40", "col41"
)


# Transformarea variabilelor categorice în factori
data$sex <- as.factor(data$sex)
data$amenzi <- ifelse(data$amenzi == "Da", 1, 0)
data$amenzi <- as.factor(data$amenzi) 
# Variabilă numerică: câte amenzi a primit?
data$nr_amenzi <- as.numeric(as.character(data$nr_amenzi))

data$viteza_max <- as.numeric(data$viteza_max)  # Viteză maximă raportată
data$nr_accidente_majore <- as.numeric(data$nr_accidente_majore)
data$accidente <- as.numeric(data$accidente)  # Număr de accidente
data$accidente_majore <- ifelse(data$accidente_majore == "Da", 1, 0)

# Scorul de anxietate din DASS-21 (7 itemi standard)
anx_items <- c("uscatura_gura", "dificultate_respiratie", "tremurat", 
               "ingrijorare_panica", "simt_panca", "activitate_inima", "speriat_fara_motiv")


for (col in anx_items) {
  data[[col]] <- as.numeric(as.character(data[[col]]))
}

# scorul total de anxietate
data$anxietate <- rowSums(data[, anx_items], na.rm = TRUE)

# Verificare scor mediu și distribuție
summary(data$anxietate)
hist(data$anxietate, main = "Distribuția scorului de anxietate (DASS-21)", xlab = "Scor Anxietate")

# 4. Statistici descriptive pentru variabilele cheie
describeBy(data$viteza_max, group = data$sex, mat = TRUE)
describeBy(data$nr_accidente_majore, group = data$sex, mat = TRUE)
describeBy(data$nr_amenzi, group = data$sex, mat = TRUE)
describeBy(data$anxietate, group = data$sex, mat = TRUE)

# Vizualizare distribuție viteză maximă pe sexe 
ggplot(data, aes(x = sex, y = viteza_max)) +
  geom_boxplot(fill = c("#FFD1DC", "#ADD8E6")) +
  labs(title = "Distribuția Vitezei Maxime pe Sex", y = "Viteză Maximă (km/h)") +
  theme_minimal()

# 5. Corelație între anxietate și viteză
cor_anxietate_viteza <- cor.test(data$anxietate, data$viteza_max, method = "spearman")
print(cor_anxietate_viteza)

ggplot(data, aes(x = anxietate, y = viteza_max)) +
  geom_point(color = "steelblue") +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(title = "Corelația dintre Anxietate și Viteză Maximă", 
       x = "Scor Anxietate (DASS-21)", 
       y = "Viteză Maximă (km/h)") +
  theme_minimal()

# 6. Regresie liniară pentru a controla genul
model_regresie <- lm(viteza_max ~ anxietate + sex, data = data)
summary(model_regresie)

# 7. Analiza de mediere: Anxietatea mediază relația dintre gen și viteză
model_Y <- lm(viteza_max ~ sex + anxietate, data = data)
model_M <- lm(anxietate ~ sex, data = data)

sum(complete.cases(data[, c("viteza_max", "sex", "anxietate")]))

# valori lipsă în variabile
colSums(is.na(data[, c("viteza_max", "anxietate", "sex")]))

mediation_data <- na.omit(data[, c("viteza_max", "sex", "anxietate")])

model_M <- lm(anxietate ~ sex, data = mediation_data)
model_Y <- lm(viteza_max ~ sex + anxietate, data = mediation_data)

analiza_mediere <- mediation::mediate(
  model_M, model_Y,
  treat = "sex",
  mediator = "anxietate",
  boot = TRUE,
  sims = 1000
)

summary(analiza_mediere)

# Verificarea normalității distribuțiilor
shapiro.test(data$viteza_max)
shapiro.test(data$anxietate)

# Ipoteza 1: Femeile raportează viteze maxime mai scăzute decât bărbații
# Test t independent (dacă datele sunt normale)
t_test_viteza <- t.test(viteza_max ~ sex, data = data, var.equal = TRUE)
print(t_test_viteza)

# Test Mann-Whitney U (dacă datele nu sunt normale)
wilcox_test_viteza <- wilcox.test(viteza_max ~ sex, data = data)
print(wilcox_test_viteza)

install.packages("effsize")
library(effsize)
cohens_d_viteza <- cohen.d(viteza_max ~ sex, data = data)
print(cohens_d_viteza)


# Ipoteza 2: Femeile au mai puține accidente decât bărbații
# Test chi-pătrat pentru diferențe în frecvența accidentelor
chisq_accidente <- chisq.test(table(data$accidente_majore, data$sex))
print(chisq_accidente)

# Test Mann-Whitney U pentru numărul de accidente  
wilcox_accidente <- wilcox.test(nr_accidente_majore ~ sex, data = data)
print(wilcox_accidente)

# Ipoteza 3: Femeile primesc mai puține amenzi decât bărbații  
# Test chi-pătrat pentru diferențe în frecvența amenzilor
chisq_amenzi <- chisq.test(table(data$amenzi, data$sex))
print(chisq_amenzi)

# Test Mann-Whitney U pentru numărul de amenzi  
wilcox_amenzi <- wilcox.test(nr_amenzi ~ sex, data = data)
print(wilcox_amenzi)

# Ipoteza 4: Anxietatea corelează negativ cu viteza maximă 
# Corelația Spearman (dacă datele nu sunt normale)
cor_anxietate_viteza <- cor.test(data$anxietate, data$viteza_max, method = "spearman")
print(cor_anxietate_viteza)

# Regresie liniară pentru a controla genul
model_regresie <- lm(viteza_max ~ anxietate + sex, data = data)
summary(model_regresie)

# Select only complete cases for all variables involved in both models
complete_data <- data[complete.cases(data[, c("viteza_max", "sex", "anxietate")]), ]

# Fit mediator model (anxietate ~ sex) on complete_data
model_M <- lm(anxietate ~ sex, data = complete_data)
# Fit outcome model (viteza_max ~ sex + anxietate) on the same complete_data
model_Y <- lm(viteza_max ~ sex + anxietate, data = complete_data)
# Analiza de mediere
analiza_mediere <- mediation::mediate(model_M, model_Y, treat = "sex", mediator = "anxietate", boot = TRUE, sims = 1000)
summary(analiza_mediere)

# Calculul puterii statistice
# Puterea pentru testul t (Ipoteza 1)
if (!is.null(cohens_d_viteza$estimate)) {
  pwr.t.test(n = nrow(data)/2, d = cohens_d_viteza$estimate, sig.level = 0.05,
             type = "two.sample", alternative = "two.sided")
}

# Puterea pentru corelația anxietate-viteză
if (!is.null(cor_anxietate_viteza$estimate)) {
  pwr.r.test(r = cor_anxietate_viteza$estimate, n = nrow(data), sig.level = 0.05)
}

# Salvarea rezultatelor într-un fișier text
sink("rezultate_analiza.txt")
print(t_test_viteza)
print(wilcox_test_viteza)
print(chisq_accidente)
print(chisq_amenzi) 
print(cor_anxietate_viteza)
print(summary(model_regresie))
print(summary(analiza_mediere))
sink()