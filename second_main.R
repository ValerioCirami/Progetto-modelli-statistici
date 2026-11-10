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

# 1. Preparazione del dataset completo fin dall'inizio (n = 1000)
# Assicuriamoci che 'd' contenga già tutte le variabili esplicative fin dall'inizio
pos <- match(d$id, data_full$id)

d$grade        <- data_full$grade[pos]
d$condition    <- data_full$condition[pos]
d$yr_built     <- data_full$yr_built[pos]
d$yr_renovated <- data_full$yr_renovated[pos]
d$lat_num      <- as.numeric(as.character(data_full$lat[pos]))
d$long_num     <- as.numeric(as.character(data_full$long[pos]))
d$zipcode      <- factor(data_full$zipcode[pos])

# Latitudine centrata
d$lat_c        <- d$lat_num - mean(d$lat_num)

# 2. Correlazioni tra tutte le variabili quantitative
num_cols_all <- c("price", "sqft_living", "sqft_lot", "bedrooms", 
                  "bathrooms", "floors", "grade", "lat_num", "yr_built")
cor_matrix_all <- cor(d[, num_cols_all])
round(cor_matrix_all, 2)


ggpairs(d[, c("price", "sqft_living", "sqft_lot", "grade", "lat_num")],
        lower = list(continuous = wrap("points", alpha = 0.3, size = 0.8)),
        diag  = list(continuous = wrap("densityDiag", fill = "lightblue", alpha = 0.5)),
        title = "Analisi Esplorativa Bivariata Variabili Grezze (n = 1000)")
# 3. Correlazioni tra le variabili in scala logaritmica / centrate
d$log_price       <- log(d$price)
d$log_sqft_living <- log(d$sqft_living)
d$log_sqft_lot    <- log(d$sqft_lot)

num_cols_log <- c("log_price", "log_sqft_living", "log_sqft_lot", 
                  "bathrooms", "grade", "lat_c")
round(cor(d[, num_cols_log]), 2)

ggpairs(d[, c("log_price", "log_sqft_living", "log_sqft_lot", "grade", "lat_num")],
        lower = list(continuous = wrap("points", alpha = 0.3, size = 0.8)),
        diag  = list(continuous = wrap("densityDiag", fill = "lightgreen", alpha = 0.5)),
        title = "Analisi Bivariata Variabili Trasformate (n = 1000)")

#ANALISI ESPLORATIVA V. QUALITATIVE
# 1. Creazione delle variabili categoriali in 'd'
d$bed_cat <- cut(d$bedrooms, 
                 breaks = c(-Inf, 2, 3, 4, Inf), 
                 labels = c("<=2", "3", "4", ">=5"))

d$floors_cat <- cut(d$floors, 
                    breaks = c(0, 1, 1.5, 2, Inf), 
                    labels = c("1", "1.5", "2", ">=2.5"))

d$view_bin <- factor(ifelse(as.numeric(as.character(d$view)) == 0, "No", "Yes"))
par(mfrow = c(2, 3))
boxplot(log_price ~ waterfront, data = d, col = "lightblue", main = "log_price vs waterfront")
boxplot(log_price ~ view_bin, data = d, col = "lavender", main = "log_price vs view_bin")
boxplot(log_price ~ floors_cat, data = d, col = "wheat", main = "log_price vs floors_cat")
boxplot(log_price ~ bed_cat, data = d, col = "lightcyan", main = "log_price vs bed_cat")
boxplot(log_price ~ factor(grade), data = d, col = "orange", main = "log_price vs grade")
boxplot(log_price ~ factor(condition), data = d, col = "lightyellow", main = "log_price vs condition")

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
# Salvataggio della figura diagnostica pulita
png("diag_modelli_semplici.png", width = 10, height = 12, units = "in", res = 300)

# Impostazione della griglia 3x2 e dei margini (mar e oma)
par(mfrow = c(3, 2), mar = c(4.5, 4.5, 3, 1.5), oma = c(0, 0, 3, 0))

# --- fit1 (Superficie) ---
plot(fit1, which = 1, col = rgb(0.2, 0.4, 0.8, 0.4), pch = 16, 
     caption = "", sub.caption = "")
title(main = "fit1: Residuals vs Fitted", line = 1)

plot(fit1, which = 2, col = rgb(0.2, 0.4, 0.8, 0.4), pch = 16, 
     caption = "", sub.caption = "")
title(main = "fit1: Normal Q-Q Plot", line = 1)

# --- fit_wf (Waterfront) ---
plot(fit_wf, which = 1, col = rgb(0.8, 0.3, 0.3, 0.4), pch = 16, 
     caption = "", sub.caption = "")
title(main = "fit_wf: Residuals vs Fitted", line = 1)

plot(fit_wf, which = 2, col = rgb(0.8, 0.3, 0.3, 0.4), pch = 16, 
     caption = "", sub.caption = "")
title(main = "fit_wf: Normal Q-Q Plot", line = 1)

# --- fit_view (View) ---
plot(fit_view, which = 1, col = rgb(0.2, 0.7, 0.3, 0.4), pch = 16, 
     caption = "", sub.caption = "")
title(main = "fit_view: Residuals vs Fitted", line = 1)

plot(fit_view, which = 2, col = rgb(0.2, 0.7, 0.3, 0.4), pch = 16, 
     caption = "", sub.caption = "")
title(main = "fit_view: Normal Q-Q Plot", line = 1)

# Titolo principale esterno
mtext("Diagnostica dei Residui per i Modelli Semplici", outer = TRUE, cex = 1.3, font = 2, line = 1)

dev.off()
# Modello esteso con interazione tra grade e anno di costruzione
fit_interazione <- lm(log_price ~ log_sqft_living + waterfront + view_bin + 
                        bathrooms + floors_cat + bed_cat + grade + 
                        lat_c + I(lat_c^2) + yr_built + grade:yr_built, data = d)

# Test F / ANOVA per verificare se l'interazione e yr_built sono necessari
anova(fit_4B_centrato, fit_interazione)
summary(fit_interazione)
