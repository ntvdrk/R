# Подгружаем необходимые модули
library(readr)
library(ggplot2)
library(rstatix)
library(moments)
library(outliers)
library(EnvStats)

# Загружаем файл с данными и создаем из него набор данных
insurance <- read_csv("D:/Micro/RInfA/LR_outliers/insurance.csv")
View(insurance)
class(insurance)
nrow(insurance)

insurance$region <- as.factor(insurance$region)
insurance$sex <- as.factor(insurance$sex)
insurance$smoker <- as.factor(insurance$smoker)

# Описательная статистика
summary(insurance$bmi)

# Гистограммы
ggplot(data = insurance, mapping = aes(x = bmi)) +
  geom_histogram()
ggplot(data = insurance, mapping = aes(x = age)) +
  geom_histogram()
ggplot(data = insurance, mapping = aes(x = charges)) +
  geom_histogram()
# Ящики с усиками
ggplot(data = insurance, mapping = aes(x = bmi)) +
  geom_boxplot()
ggplot(data = insurance, mapping = aes(x = age)) +
  geom_boxplot()
ggplot(data = insurance, mapping = aes(x = charges)) +
  geom_boxplot()
# просмотр выбросов
identify_outliers(data = insurance, variable = "bmi")
# Маркируем выбросы
out <- boxplot.stats(insurance$bmi)$out
insurance$outMeIQR <- FALSE
insurance$outMeIQR[insurance$bmi %in% c(out)] <- TRUE
summary(insurance$outMeIQR)

# Тестирование на нормальность
# Расчет ассиметрии и эксцесса
skewness(insurance$bmi)
skewness(insurance$age)
skewness(insurance$charges)
kurtosis(insurance$bmi)
kurtosis(rnorm(1000))
# QQ-Plot
qqnorm(y = insurance$bmi)
qqnorm(y = insurance$charges)
qqnorm(y = insurance$age)
# Эмпирическая и теоретическая плотность
ggplot(data = insurance, mapping = aes(x = age)) +
    geom_function(fun = dnorm, args = list(mean = mean(insurance$age), sd = sd(insurance$age)), color = "red") +
    geom_density()
ggplot(data = insurance, mapping = aes(x = bmi)) +
  geom_function(fun = dnorm, args = list(mean = mean(insurance$bmi), sd = sd(insurance$bmi)), color = "red") +
  geom_density()
qqnorm(y = insurance$bmi)
qqnorm(y = insurance$charges)
qqnorm(y = insurance$age)
# Тесты Шапиро-Уилса и Хархе- Берра 
shapiro.test(insurance$bmi)
jarque.test(insurance$bmi)

# Анализ выбросов на основе стандартного нормального закона
insurance$zbmi <- scale(insurance$bmi)
mean(insurance$zbmi)
sd(insurance$zbmi)
insurance$outStNorm <- FALSE
insurance$outStNorm[insurance$zbmi < -3 | insurance$zbmi > 3] <- TRUE
summary(insurance$outStNorm)

# Статистические тесты на наличие выбросов
grubbs.test(insurance$bmi)
grubbs.test(insurance$bmi, type=11)
grubbs.test(insurance$bmi, opposite = TRUE)
dixon.test(insurance$bmi)
rosnerTest(insurance$charges)
rosnerTest(insurance$charges, k=5)
