library(dplyr)
library(ggplot2)
library(scales)
library(forcats)
library(tidyverse)
library(haven)
library(rstatix)
library(pROC)
library(caret)

load('casen_2024.RData')
casen_2024 <- casen_2024 %>% mutate(variable = as_factor(disc_wg))

casen_2024 <- casen_2024 %>% 
  filter(pobreza_multi_2015 %in% c(0, 1))
casen_2024$pobreza_multi_2015


#base de datos utilizando los hogares
hogares_disc <- casen_2024 %>%
  group_by(folio) %>%
  summarise(
    id_vivienda = first(id_vivienda),
    region = first(region),
    pobreza_multi_2015 = first(pobreza_multi_2015),
    n_personas = n(),
    disc_5_14 = any(disc_wg == 1 & edad >= 5 & edad < 15, na.rm = TRUE),
    disc_15mas = any(disc_wg == 1 & edad >= 15, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    tipo_hogar_disc = case_when(
      !disc_5_14 & !disc_15mas ~ "Sin discapacidad",
      disc_5_14 & !disc_15mas ~ "Discapacidad 5-14",
      !disc_5_14 & disc_15mas ~ "Discapacidad 15+",
      TRUE ~ NA_character_
    )
  )

#categorizamos la variable cantidad de personas por hogar
hogares_disc <- hogares_disc %>%
  mutate(tamano_hogar = case_when(n_personas >= 1 & n_personas <= 3 ~ "1 a 3 personas",
                                  n_personas >= 4 & n_personas <= 6 ~ "4 a 6 personas", n_personas >= 7 ~ "7 o más personas", TRUE ~ NA_character_),
         tamano_hogar = factor(tamano_hogar, levels = c("1 a 3 personas", "4 a 6 personas", "7 o más personas")))

set.seed(3007)

idx <- createDataPartition(
  hogares_disc$pobreza_multi_2015,
  p = 0.8,
  list = FALSE
)

train <- hogares_disc[idx, ]
test  <- hogares_disc[-idx, ]

hogares_disc <- hogares_disc %>%
  filter(!is.na(tipo_hogar_disc))

prop.table(table(train$pobreza_multi_2015))

#se agrega la variable a la base de datos
casen_2024 <- casen_2024 %>%
  left_join(
    hogares_disc %>% select(folio, tipo_hogar_disc),
    by = "folio"
  )

#se hace factor con 3 niveles 
casen_2024$tipo_hogar_disc <- factor(
  casen_2024$tipo_hogar_disc,
  levels = c(
    "Sin discapacidad",
    "Discapacidad 5-14",
    "Discapacidad 15+"
  )
)

#modelo pob multidimensional 
modelo_pob_multi <- glm(
  pobreza_multi_2015 ~ tipo_hogar_disc + tamano_hogar,
  data = train,
  family = binomial()
)
summary(modelo_pob_multi)

## gvif
# Multicolinealidad
library(car)
vif_pob <- vif(modelo_pob_multi)
vif_pob

#### CURVA ROC Y AUC
prob_test <- predict(
  modelo_pob_multi,
  newdata = test,
  type = "response")

roc_obj <- roc(
  test$pobreza_multi_2015,
  prob_test)

auc(roc_obj)
plot(roc_obj, main = "Curva ROC - Modelo discapacidad vs. pobreza multidimensional")

#matriz de confusión
pred_class <- ifelse(prob_test > 0.5, 1, 0)

test$pobreza_multi_2015 <- factor(test$pobreza_multi_2015, levels = c(0, 1), labels = c("No", "Sí"))
pred_class <- factor(pred_class, levels = c(0, 1), labels = c("No", "Sí"))

matriz <- confusionMatrix(data = pred_class, reference = test$pobreza_multi_2015, positive = "Sí")

print(matriz)

# distancia de cook
cook_pob <- cooks.distance(modelo_pob_multi)

# Umbral común: 4/n
umbral_cook_pob <- 4 / nobs(modelo_pob_multi)

# Cantidad de observaciones sobre el umbral
sum(cook_pob > umbral_cook_pob)

# Porcentaje de observaciones sobre el umbral
mean(cook_pob > umbral_cook_pob) * 100

# Valor máximo de Cook
max(cook_pob)

# Gráfico
plot(cook_pob, type = "h", main = "Distancia de Cook - Modelo pobreza multidimensional", ylab = "Distancia de Cook", xlab = "Observación")

abline(h = umbral_cook_pob, col = "red", lty = 2)

# JEFATURA Variable res si jefatura tiene disc o no
set.seed(3007)

jefaturas <- casen_2024 %>% filter(pco1 == 1, disc_wg %in% c(0, 1)) %>%
  transmute(folio, disc_jefe_bin = factor(ifelse(disc_wg == 1, "Sí", "No"), levels = c("No", "Sí")),
            edad_jefe = edad, sexo_jefe = case_when(sexo == 1 ~ "Hombre", sexo == 2 ~ "Mujer", TRUE ~ NA_character_))

base_jefatura <- hogares_disc %>% left_join(jefaturas, by = "folio") %>%
  filter(pobreza_multi_2015 %in% c(0, 1), !is.na(disc_jefe_bin), !is.na(edad_jefe),
         !is.na(sexo_jefe), !is.na(n_personas)) %>%
  mutate(sexo_jefe = relevel(factor(sexo_jefe), ref = "Hombre"), pobreza_multi_factor = factor(
    pobreza_multi_2015, levels = c(0, 1), labels = c("No pobre multidimensional", "Pobre multidimensional")))

# distribución de la var resp
table(base_jefatura$disc_jefe_bin)
prop.table(table(base_jefatura$disc_jefe_bin)) * 100

base_jefatura <- base_jefatura %>%
  mutate(grupo_edad_jefe = case_when(edad_jefe < 40 ~ "Menor de 40",
      edad_jefe >= 40 & edad_jefe < 60 ~ "40 a 59",
      edad_jefe >= 60 ~ "60 o más",
      TRUE ~ NA_character_),
    grupo_edad_jefe = factor(grupo_edad_jefe,
      levels = c("Menor de 40", "40 a 59", "60 o más")),) %>%
  filter(!is.na(grupo_edad_jefe), !is.na(tamano_hogar))

# train test 80-20
idx_jef <- createDataPartition(base_jefatura$disc_jefe_bin, p = 0.8, list = FALSE)
train_jefatura <- base_jefatura[idx_jef, ]
test_jefatura  <- base_jefatura[-idx_jef, ]

# proporciones en train y test
prop.table(table(train_jefatura$disc_jefe_bin)) * 100
prop.table(table(test_jefatura$disc_jefe_bin)) * 100

# Modelo 1: sexo y edad de la jefatura
modelo_jefatura_1 <- glm(disc_jefe_bin ~ sexo_jefe + grupo_edad_jefe, data = train_jefatura, family = binomial(link = "logit"))
summary(modelo_jefatura_1)

# Modelo 2: agrega pobreza multidimensional
modelo_jefatura_2 <- glm(disc_jefe_bin ~ sexo_jefe + grupo_edad_jefe + pobreza_multi_factor, data = train_jefatura, family = binomial(link = "logit"))
summary(modelo_jefatura_2)

# Modelo 3: agrega tamaño del hogar
modelo_jefatura_3 <- glm(disc_jefe_bin ~ sexo_jefe + grupo_edad_jefe + pobreza_multi_factor + tamano_hogar, data = train_jefatura, family = binomial(link = "logit"))
summary(modelo_jefatura_3)

# comparar
AIC(modelo_jefatura_1, modelo_jefatura_2, modelo_jefatura_3)
anova(modelo_jefatura_1, modelo_jefatura_2, modelo_jefatura_3, test = "Chisq")

# Matriz de confusión + ROC + AUC CORRTE ÓPTIMO CON YOUDEN
# Probabilidades en train
prob_train <- predict(modelo_jefatura_3, newdata = train_jefatura, type = "response")

# Curva ROC en train
roc_train <- roc(response = train_jefatura$disc_jefe_bin, predictor = prob_train, levels = c("No", "Sí"), quiet = TRUE)

# Corte óptimo
corte_optimo <- coords(roc_train, x = "best", best.method = "youden", ret = "threshold", transpose = FALSE)

# Convertirlo a número
corte_optimo <- as.numeric(corte_optimo$threshold[1])
corte_optimo

# Probabilidades en test
prob_test <- predict(modelo_jefatura_3, newdata = test_jefatura,type = "response")

# Predicción usando el corte óptimo
pred_test <- factor(ifelse(prob_test >= corte_optimo, "Sí", "No"), levels = c("No", "Sí"))

# Revisar que tengan el mismo largo
length(pred_test)
length(test_jefatura$disc_jefe_bin)

matriz <- confusionMatrix(data = pred_test, reference = test_jefatura$disc_jefe_bin, positive = "Sí")

# Ver matriz de confusión con corte óptimo
matriz

# Curva ROC y AUC en test
curva_roc <- roc(response = test_jefatura$disc_jefe_bin, predictor = prob_test, levels = c("No", "Sí"), quiet = TRUE)
auc_jefatura <- auc(curva_roc)
auc_jefatura

plot(curva_roc, main = "Curva ROC - Modelo discapacidad en jefatura")

# Multicolinealidad
library(car)
vif_jefatura <- vif(modelo_jefatura_3)
vif_jefatura

# cook
cook_jefatura <- cooks.distance(modelo_jefatura_3)

# Umbral común: 4/n
umbral_cook_jefatura <- 4 / nobs(modelo_jefatura_3)

# Cantidad de observaciones sobre el umbral
sum(cook_jefatura > umbral_cook_jefatura)

# Porcentaje de observaciones sobre el umbral
mean(cook_jefatura > umbral_cook_jefatura) * 100

# Valor máximo de Cook
max(cook_jefatura)

# Gráfico
plot(cook_jefatura, type = "h", main = "Distancia de Cook - Modelo jefatura", ylab = "Distancia de Cook", xlab = "Observación")

abline(h = umbral_cook_jefatura, col = "red", lty = 2)

