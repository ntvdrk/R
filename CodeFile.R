library(readxl)
library(ggplot2)
library(AER)
library(MASS)

# Считываем данные
base <- read_excel("D:/Micro/RInfA/LR_Tobit/base.xlsx")
View(base)
# Преобразовываем переменные в правильные типы
list_vars <-colnames(base)
list_vars
list_db <- list_vars[-c(1,2)]
for (i in list_db) {
  base[[i]] <- as.double(base[[i]])
}
base$cen <- ifelse(substr(base$secchi, 1, 1) == '>', 0, 1)
base$secchi <- ifelse(substr(base$secchi, 1, 1) == '>', substr(base$secchi, 3 , length(base$secchi)) , base$secchi)
base$secchi <- as.double(base$secchi)
summary(as.factor(base$cen))
base$right <- Inf
base$right <- ifelse(base$cen == 1, Inf, base$secchi)
# Оцениваем обычную регрессию прозрачности воды на характеристики воды
model_lm <- lm(data = base, secchi ~ alkalinity + calcium + chloride + chlorophyll_a_total + nitrite)
summary(model_lm)
# Оцениваем tobit- регрессию прозрачности воды на характеристики воды
model_tobit <- tobit(data = base, secchi ~ alkalinity + calcium + chloride + chlorophyll_a_total + nitrite, right = base$right)
summary(model_tobit)
lrtest(model_tobit)

model_tobit_2 <- tobit(data = base, secchi ~ alkalinity + calcium + chloride + 
                         chlorophyll_a_total + nitrite + sodium + hardness +
                         potassium + magnesium + ammonium +
                         phosphorus_total + silicates + sulphate, right = base$right)
summary(model_tobit_2)

anova(model_tobit, model_tobit_2)
lrtest(model_tobit, model_tobit_2)
anova(model_tobit, model_lm)
lrtest(model_tobit, model_lm)
AIC(model_tobit, model_lm)
BIC(model_tobit, model_lm)


