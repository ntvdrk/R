library(survival)
library(survminer)
library(readxl)

# Загружаем данные
base <- read_excel("D:/Micro/RInfA/LR_Survival/cirrhosis.xlsx")
View(base)
# Преобразовываем переменные в правильные типы
list_db <- c("N_Days", "Age", "Bilirubin", "Cholesterol", "Albumin", "Copper",
          "Alk_Phos", "SGOT", "Tryglicerides", "Platelets", "Prothrombin")
list_fr <- c("Status", "Drug", "Sex", "Ascites", "Hepatomegaly",
             "Spiders", "Edema")

for (i in list_db) {
  base[[i]] <- as.double(base[[i]])
}
for (i in list_fr) {
  base[[i]] <- as.factor(base[[i]])
}
# Готовим признак цензурирования
summary(base$Status)
base$StatusCD <- NA
base$StatusCD[(base$Status == "C") | (base$Status == "CL")] <- 0
base$StatusCD[base$Status == "D"] <- 1
surv_object <- Surv(time = base$N_Days, event = base$StatusCD, type = 'right')

# Строим кривую общую выживаемости 
KM_fit <- survfit(surv_object ~ 1, data = base)
surv_median(KM_fit)
ggsurvplot(KM_fit, data = base)

# Строим кривую выживаемости по стадиям болезни
KM_fit_byStage <- survfit(surv_object ~ Stage, data = base)
surv_median(KM_fit_byStage)
ggsurvplot(KM_fit_byStage, data = base)

# Оцениваем регрессию Кокса (модель пропорциональных рисков)
model_1 <- coxph(surv_object ~ Age + Sex + Stage, data = base)
summary(model_1)
anova(model_1)
# Оцениваем вторую и третью регрессии и сравниваем модели между собой
model_2 <- coxph(surv_object ~ Age + Sex + Stage + Bilirubin, data = base)
summary(model_2)
anova(model_1, model_2)
model_3 <- coxph(surv_object ~ Sex + Stage + Bilirubin, data = base)
summary(model_3)
anova(model_1, model_3)
# Тестируем условие пропорциональности
zp <- cox.zph(model_1)
zp
# Прогнозируем по модели Кокса
NewData <- read.delim("D:/Micro/RInfA/LR_Survival/NewData.txt", stringsAsFactors=TRUE)
NewData$Stage <- as.factor(NewData$Stage)
PredData <- survfit(model_1, newdata= NewData)
ggsurvplot(PredData, data = NewData, conf.int = FALSE)
