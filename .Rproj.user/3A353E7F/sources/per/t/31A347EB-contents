library(GGally)
library(lmtest)
library(car)

data_full = read.csv2("kc_house_data.csv", sep = ",")
summary(data)
dim(data)

selected_cols <- c("id", "date", "price", "bedrooms", "bathrooms", 
                   "sqft_living", "sqft_lot", "floors", "waterfront", "view")

data = data_full[, selected_cols]
summary(data)

data$price     <- as.numeric(gsub(",", ".", as.character(data$price)))
data$bathrooms <- as.numeric(gsub(",", ".", as.character(data$bathrooms)))
data$floors    <- as.numeric(gsub(",", ".", as.character(data$floors)))

col_interessanti <- c("price", "bedrooms", "bathrooms", "sqft_living", 
                      "sqft_lot", "floors", "waterfront", "view")

df <- data[, col_interessanti]
df <- df[df$bedrooms < 30, ] # pulizia outlier evidente
df <- na.omit(df)
data = na.omit(data)
summary(data)
data <- data[data$bedrooms < 30, ]
num_cols <- c("price", "bedrooms", "bathrooms", "sqft_living", "sqft_lot", "floors", "view")
cor_matrix <- cor(df[, num_cols])
round(cor_matrix, 2)

set.seed(123)

# Campionamento di 1000 unità
idx_1000 <- sample(1:nrow(df), 1000)
d <- data[idx_1000, ]
d$waterfront <- factor(d$waterfront, levels = c(0, 1), labels = c("No", "Yes"))
d$view       <- factor(d$view)

num_cols <- c("price", "bedrooms", "bathrooms", "sqft_living", "sqft_lot", "floors", "view")
cor_matrix <- cor(d[, num_cols])
round(cor_matrix, 2)

ggpairs(d[, c("price", "sqft_living", "sqft_lot", "bedrooms", "bathrooms", "waterfront", "view", "grade")],
        lower = list(continuous = wrap("points", alpha = 0.3, size = 0.8)),
        diag = list(continuous = wrap("densityDiag", fill = "lightblue", alpha = 0.5)),
        title = "Analisi Esplorativa Bivariata (n = 1000)")

d$log_price = log(d$price)
d$log_sqft_living <- log(d$sqft_living)
d$log_sqft_lot    <- log(d$sqft_lot)

ggpairs(d[, c("log_price", "log_sqft_living", "log_sqft_lot", "bedrooms", "bathrooms", "")],
        lower = list(continuous = wrap("points", alpha = 0.3, size = 0.8)),
        diag = list(continuous = wrap("densityDiag", fill = "lightgreen", alpha = 0.5)),
        title = "Analisi Bivariata Variabili Quantitative (n = 1000)")

#################################################à
#ANALISI V. QUALITATIVE

# 1. Creazione delle variabili categoriali in 'd'
d$bed_cat <- cut(d$bedrooms, 
                 breaks = c(-Inf, 2, 3, 4, Inf), 
                 labels = c("<=2", "3", "4", ">=5"))

d$floors_cat <- cut(d$floors, 
                    breaks = c(0, 1, 1.5, 2, Inf), 
                    labels = c("1", "1.5", "2", ">=2.5"))

d$view_bin <- factor(ifelse(as.numeric(as.character(d$view)) == 0, "No", "Yes"))
cat("--- Frequenze waterfront ---\n")
print(table(d$waterfront))

cat("\n--- Frequenze view ---\n")
print(table(d$view))

cat("\n--- Frequenze floors ---\n")
print(table(d$floors))

cat("\n--- Frequenze bedrooms ---\n")
print(table(d$bedrooms))

cat("\n--- Frequenze bathrooms (arrotondate per visione d'insieme) ---\n")
print(table(round(d$bathrooms, 1)))

par(mfrow = c(2, 3))
boxplot(log_price ~ waterfront, data = d, col = "lightblue", 
        main = "log_price vs waterfront", xlab = "waterfront", ylab = "log(price)")
boxplot(log_price ~ view, data = d, col = "lavender", 
        main = "log_price vs view", xlab = "view", ylab = "log(price)")
boxplot(log_price ~ factor(floors), data = d, col = "wheat", 
        main = "log_price vs floors", xlab = "floors", ylab = "log(price)")
boxplot(log_price ~ factor(bedrooms), data = d, col = "lightcyan", 
        main = "log_price vs bedrooms", xlab = "bedrooms", ylab = "log(price)")
boxplot(log_price ~ factor(round(bathrooms)), data = d, col = "lightpink", 
        main = "log_price vs bathrooms (arrotondati)", xlab = "bathrooms", ylab = "log(price)")

d$bed_cat <- cut(d$bedrooms, 
                 breaks = c(-Inf, 2, 3, 4, Inf), 
                 labels = c("<=2", "3", "4", ">=5"))
d$floors_cat <- cut(d$floors, 
                    breaks = c(0, 1, 1.5, 2, Inf), 
                    labels = c("1", "1.5", "2", ">=2.5"))
#versione binaria di view
d$view_bin <- factor(ifelse(as.numeric(as.character(d$view)) == 0, "No", "Yes"))
#versione numerica
d$view_num <- as.numeric(as.character(d$view))

cat("--- Frequenze bed_cat ---\n")
print(table(d$bed_cat))

cat("\n--- Frequenze floors_cat ---\n")
print(table(d$floors_cat))

cat("\n--- Frequenze view_bin ---\n")
print(table(d$view_bin))

##################################################
# MODELLI LINEARI SEMPLICI

#modello numerico

fit1 = lm(log_price ~ log_sqft_living, data = d)
summary(fit1)

#modello semplice con waterfront
fit_wf <- lm(log_price ~ waterfront, data = d)
summary(fit_wf)

fit_view <- lm(log_price ~ view_bin, data = d)
summary(fit_view)

par(mfrow = c(3,2))

# Residui di fit1 (solo superficie)
plot(fit1, which = 1, main = "fit1: Res vs Fitted")
plot(fit1, which = 2, main = "fit1: Q-Q Plot")

# Residui di fit_wf (solo waterfront)
plot(fit_wf, which = 1, main = "fit_wf: Res vs Fitted")
plot(fit_wf, which = 2, main = "fit_wf: Q-Q Plot")

# Residui di fit_view (solo view_bin)
plot(fit_view, which = 1, main = "fit_view: Res vs Fitted")
plot(fit_view, which = 2, main = "fit_view: Q-Q Plot")


##############################################
#MODELLO MULTIPLO
fit_2A = lm(log_price ~ log_sqft_living + waterfront, data = d)
fit_2B = lm(log_price ~ log_sqft_living + waterfront + view_bin, data = d)

cat("=== MODELLO 2A (Living + Waterfront) ===\n")
summary(fit_2A)

cat("\n=== MODELLO 2B (Living + Waterfront + View) ===\n")
summary(fit_2B)

anova(fit_2A, fit_2B)

res_2B = resid(fit_2B)

par(mfrow = c(2, 2))

# 1. Residui vs log_sqft_lot
plot(d$log_sqft_lot, res_2B, pch = 16, col = rgb(0,0,0,0.2),
     xlab = "log(sqft_lot)", ylab = "Residui fit_2B", main = "Residui vs log(sqft_lot)")
abline(h = 0, col = "red", lty = 2)
lines(lowess(d$log_sqft_lot, res_2B), col = "blue", lwd = 2)

# 2. Residui vs bathrooms
plot(d$bathrooms, res_2B, pch = 16, col = rgb(0,0,0,0.2),
     xlab = "bathrooms", ylab = "Residui fit_2B", main = "Residui vs bathrooms")
abline(h = 0, col = "red", lty = 2)
lines(lowess(d$bathrooms, res_2B), col = "blue", lwd = 2)

# 3. Residui vs bed_cat
boxplot(res_2B ~ d$bed_cat, col = "lightcyan",
        xlab = "bed_cat", ylab = "Residui fit_2B", main = "Residui vs bed_cat")
abline(h = 0, col = "red", lty = 2)

# 4. Residui vs floors_cat
boxplot(res_2B ~ d$floors_cat, col = "wheat",
        xlab = "floors_cat", ylab = "Residui fit_2B", main = "Residui vs floors_cat")
abline(h = 0, col = "red", lty = 2)

#Aggiungiao bathrooms 
fit_3A = lm(log_price ~ log_sqft_living + waterfront + view_bin + bathrooms, data = d)
fit_3B = lm(log_price ~ log_sqft_living + waterfront + view_bin + bathrooms + floors_cat, data = d)
cat("=== MODELLO 3A (+ bathrooms) ===\n")
summary(fit_3A)

cat("\n=== MODELLO 3B (+ bathrooms + floors_cat) ===\n")
summary(fit_3B)

anova(fit_2B, fit_3A, fit_3B)

res_3B <- resid(fit_3B)
par(mfrow = c(1,2))
# 1. Residui vs bed_cat
boxplot(res_3B ~ d$bed_cat, col = "lightcyan",
        xlab = "bed_cat", ylab = "Residui fit_3B", main = "Residui vs bed_cat")
abline(h = 0, col = "red", lty = 2)

# 2. Residui vs log_sqft_lot
plot(d$log_sqft_lot, res_3B, pch = 16, col = rgb(0,0,0,0.2),
     xlab = "log(sqft_lot)", ylab = "Residui fit_3B", main = "Residui vs log(sqft_lot)")
abline(h = 0, col = "red", lty = 2)
lines(lowess(d$log_sqft_lot, res_3B), col = "blue", lwd = 2)


fit_3C <- lm(log_price ~ log_sqft_living + waterfront + view_bin + 
               bathrooms + floors_cat + bed_cat, data = d)
summary(fit_3C)
anova(fit_3B, fit_3C)

#residui fit_3C
par(mfrow = c(2,2))
shapiro.test(rstandard(fit_3C))

bptest(fit_3C)
vif(fit_3C)

####################################
# Interazioni

fit_int_wf   <- lm(log_price ~ log_sqft_living * waterfront + view_bin + 
                     bathrooms + floors_cat + bed_cat, data = d)
fit_int_view <- lm(log_price ~ log_sqft_living * view_bin + waterfront + 
                     bathrooms + floors_cat + bed_cat, data = d)
fit_int_both <- lm(log_price ~ log_sqft_living * waterfront + 
                     log_sqft_living * view_bin + 
                     bathrooms + floors_cat + bed_cat, data = d)
anova(fit_3C, fit_int_wf)
anova(fit_3C, fit_int_view)
anova(fit_3C, fit_int_both)

summary(fit_int_both)

#analisi punti critici
h <- hatvalues(fit_3C)
rstud <- rstudent(fit_3C)
cook <- cooks.distance(fit_3C)
p <- length(coef(fit_3C)) # numero di parametri (11)
n <- nrow(d)              # 1000

# Soglie convenzionali
h_thr <- 2 * p / n        # soglia classica 2*p/n (0.022)
cook_thr <- 4 / (n - p)   # soglia convenzionale 4/(n-p) (circa 0.004) o 1

# 2. Grafici diagnostici di influenza
par(mfrow = c(2, 2))

# Residuals vs Leverage con curve di Cook
plot(fit_3C, which = 5)

# Indice di leva (Hat values)
plot(h, type = "h", main = "Leverage (Hat values)", ylab = "h_ii")
abline(h = h_thr, col = "red", lty = 2)

# Distanza di Cook
plot(cook, type = "h", main = "Distanza di Cook", ylab = "Cook's D")
abline(h = cook_thr, col = "red", lty = 2)

# Residuals vs Fitted
plot(fit_3C, which = 1)

#proviamo ad aggiungere variabili esplicative
d$log_price       <- log(d$price)
d$log_sqft_living <- log(d$sqft_living)
d$log_sqft_lot    <- log(d$sqft_lot)
d$waterfront <- factor(d$waterfront, levels = c(0, 1), labels = c("No", "Yes"))
d$view_bin   <- factor(ifelse(as.numeric(as.character(d$view)) == 0, "No", "Yes"))

d$bed_cat <- cut(d$bedrooms, 
                 breaks = c(-Inf, 2, 3, 4, Inf), 
                 labels = c("<=2", "3", "4", ">=5"))

d$floors_cat <- cut(d$floors, 
                    breaks = c(0, 1, 1.5, 2, Inf), 
                    labels = c("1", "1.5", "2", ">=2.5"))
names(d)
pos <- match(d$id, data_full$id)

d$grade        <- data_full$grade[pos]
d$condition    <- data_full$condition[pos]
d$yr_built     <- data_full$yr_built[pos]
d$yr_renovated <- data_full$yr_renovated[pos]
d$lat          <- data_full$lat[pos]
d$long         <- data_full$long[pos]
d$zipcode      <- factor(data_full$zipcode[pos])
names(d)

fit_check <- lm(log_price ~ log_sqft_living + waterfront + view_bin + 
                  bathrooms + floors_cat + bed_cat, data = d)
all.equal(coef(fit_3C), coef(fit_check))

res_3C = resid(fit_3C)
# Salvataggio del grafico dei residui contro le variabili escluse
png("residui_fit3C_vs_covariate.png", width = 9, height = 8, units = "in", res = 300)
par(mfrow = c(2,2))

boxplot(res_3C ~ d$grade, col = "orange",
        xlab = "grade", ylab = "Residui fit_3C", main = "Residui vs Grade")
abline(h = 0, col = "red", lty = 2)

plot(d$lat, res_3C, pch = 16, col = rgb(0,0,0,0.25),
     xlab = "lat (latitudine)", ylab = "Residui fit_3C", main = "Residui vs Latitudine")
abline(h = 0, col = "red", lty = 2)
lines(lowess(d$lat, res_3C), col = "blue", lwd = 2)

plot(d$yr_built, res_3C, pch = 16, col = rgb(0,0,0,0.25),
     xlab = "yr_built", ylab = "Residui fit_3C", main = "Residui vs Anno Costruzione")
abline(h = 0, col = "red", lty = 2)


lines(lowess(d$yr_built, res_3C), col = "blue", lwd = 2)

boxplot(res_3C ~ factor(d$condition), col = "lightyellow",
        xlab = "condition", ylab = "Residui fit_3C", main = "Residui vs Condition")
abline(h = 0, col = "red", lty = 2)

dev.off()
#includiamo lat e grade

fit_4A = lm(log_price ~ log_sqft_living + waterfront + view_bin + 
             bathrooms + floors_cat + bed_cat + grade, data = d)

fit_4B = lm(log_price ~ log_sqft_living + waterfront + view_bin + 
              bathrooms + floors_cat + bed_cat + grade + lat_num, data = d)

summary(fit_4A)
summary(fit_4B)

anova(fit_3C, fit_4A, fit_4B)
#correggiamo lat in quantitativa
d$lat_num = as.numeric(as.character(d$lat))
str(d$lat_num)

fit_4B_corr <- lm(log_price ~ log_sqft_living + waterfront + view_bin + 
                    bathrooms + floors_cat + bed_cat + grade + 
                    lat_num + I(lat_num^2), data = d)

summary(fit_4B_corr)

anova(fit_4A, fit_3C, fit_4B_corr)


fit_lat_lin  <- lm(log_price ~ log_sqft_living + waterfront + view_bin + 
                     bathrooms + floors_cat + bed_cat + grade + 
                     lat_num, data = d)

fit_lat_quad <- lm(log_price ~ log_sqft_living + waterfront + view_bin + 
                     bathrooms + floors_cat + bed_cat + grade + 
                     lat_num + I(lat_num^2), data = d)

anova(fit_lat_lin, fit_lat_quad)

par(mfrow = c(2,2))
plot(fit_4B_corr)

shapiro.test(rstandard(fit_4B_corr))
vif(fit_4B_corr)
bptest(fit_4B_corr)

#collinearità lat, centriamola
d$lat_c = d$lat_num - mean(d$lat_num)

fit_4B_centrato <- lm(log_price ~ log_sqft_living + waterfront + view_bin + 
                        bathrooms + floors_cat + bed_cat + grade + 
                        lat_c + I(lat_c^2), data = d)
summary(fit_4B_centrato)
vif(fit_4B_centrato)
shapiro.test(rstandard(fit_4B_centrato))
bptest(fit_4B_centrato)

#proviamo a vedere punti al di sopra della distanza di cook

r_stud <- rstudent(fit_4B_centrato)
cook_d <- cooks.distance(fit_4B_centrato)

outliers <- which(abs(r_stud) > 3)
cat("Numero di osservazioni con |residuo studentizzato| > 3:", length(outliers), "\n")

# Tabella delle osservazioni potenzialmente anomale
if(length(outliers) > 0) {
  print(data.frame(
    id = d$id[outliers],
    price = d$price[outliers],
    r_student = round(r_stud[outliers], 2),
    cook_D = round(cook_d[outliers], 4)
  ))
}

outliers_idx <- which(abs(r_stud) > 3)

fit_no_outliers <- lm(log_price ~ log_sqft_living + waterfront + view_bin + 
                        bathrooms + floors_cat + bed_cat + grade + 
                        lat_c + I(lat_c^2), 
                      data = d[-outliers_idx, ])
shapiro.test(rstandard(fit_no_outliers))
bptest(fit_4B_centrato)
##################################################
#previsioni
#sup = 2100 sqt
#watefront = no
#vista = no
#bagni 2.5
#piani 2
#camere 3
#grade = 8
#lat = 47.63, vicino al centro


png("outliers_diagnostica.png", width = 10, height = 5, units = "in", res = 300)
par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1.5))

# 1. Plot dei Residui Studentizzati
r_stud <- rstudent(fit_4B_centrato)
plot(r_stud, pch = 16, col = ifelse(abs(r_stud) > 3, "red", rgb(0,0,0,0.2)),
     ylab = "Residui Studentizzati", xlab = "Indice Osservazione",
     main = "Individuazione Outlier (|r*| > 3)")
abline(h = c(-3, 0, 3), col = c("blue", "red", "blue"), lty = c(2, 1, 2), lwd = 1.5)

# Evidenzia gli ID degli outlier nel grafico
outliers_idx <- which(abs(r_stud) > 3)
text(x = outliers_idx, y = r_stud[outliers_idx], 
     labels = d$id[outliers_idx], pos = 3, cex = 0.5, col = "darkred")

# 2. Plot della Distanza di Cook (Funzione corretta: cooks.distance)
cook_d <- cooks.distance(fit_4B_centrato)
plot(cook_d, type = "h", col = ifelse(cook_d > 0.02, "red", "black"),
     ylab = "Distanza di Cook", xlab = "Indice Osservazione",
     main = "Analisi Punti Influenti (Distanza di Cook)")
abline(h = 0.5, col = "red", lty = 2) # Soglia teorica di allarme

dev.off()

#PREVISIONI
nuova_casa <- data.frame(
  log_sqft_living = log(2100),
  waterfront      = factor("No", levels = levels(d$waterfront)),
  view_bin        = factor("No", levels = levels(d$view_bin)),
  bathrooms       = 2.5,
  floors_cat      = factor("2", levels = levels(d$floors_cat)),
  bed_cat         = factor("3", levels = levels(d$bed_cat)),
  grade           = 8,
  lat_num         = 47.62
)

nuova_casa$lat_c <- nuova_casa$lat_num - mean(d$lat_num)

pred_log <- predict(fit_4B_centrato, newdata = nuova_casa, 
                    interval = "prediction", level = 0.95)
print(pred_log)

pred_prezzo = exp(pred_log)
print(round(pred_prezzo, 0))

media_log = predict(fit_4B_centrato, newdata = nuova_casa, 
                    interval = "confidence", level = 0.95)
print(media_log)
media_prezzo = exp(media_log)
print(media_prezzo)
