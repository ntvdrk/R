# Загружаем пакеты
library(readr)
library(ggplot2)
library(pastecs)
library(ggridges)
library(GGally)
library(vcd)



# Загружаем файл с данными и создаем из него набор данных
base <- readRDS("D:/Micro/RInfA/LR_2_ViZ/RB2015data.RDS")
# Просмотр загруженного файла
View(base)
# Графики
# Описание переменных
# zdr_pov - склонность к здоровьесберегающему поведению
# ind_pol - пол индивида
# vozr_gr - возрастная группа
# vozr - возраст
# deti - количество детей
# sem_pol - семейное положение
# obr - уровень образования
# mp - материальное положение
# np - населенный пункт- место проживания
# nation - национальность
# SERelig - религиозный статус
# SEZdor - самооценка здоровья
# SEHappy - самооценка счастья
# SEVagno - приоритетность здоровья
# SEUverennost - уверенность в завтрашнем дне
# SEPlan - планирование собственной жизни
# ind_act - индивидуальная активность
# doverie - доверие к людям
base <- base[complete.cases(base), ]
nrow(base)
View(base)

# Рисование статистических графиков

# Визуализация количественного показателя
ggplot(data=base, mapping = aes(x = zdr_pov)) +
  geom_histogram(colour = "blue", fill = "blue", alpha = 0.1)+
  xlab("Склонность к здоровьесбережению") +
  ylab("Количество")

ggplot(data=base, mapping = aes(x = zdr_pov)) +
  geom_density(colour = "blue", fill = "blue", alpha = 0.1) +
  xlab("Склонность к здоровьесбережению") +
  ylab("Количество")

# Визуализация качественного показателя
ggplot(base, aes(x = base$SERelig))+
  geom_bar(colour = "blue", fill = "blue", alpha = 0.1)+
  xlab("Религиозный статус респондента") + 
  ylab("Количество")

# Связь между двумя количественными показателями
ggplot(data = base, mapping = aes(y = zdr_pov, x = vozr)) +
  geom_point()+
  ylab(label = "Склонность к здоровьесбережению")+
  xlab(label = "Возраст")
# Добавление третьей (качественной) переменной с помощью цвета
ggplot(data = base, mapping = aes(y = zdr_pov, x = vozr, colour = ind_pol)) +
  geom_point()+
  ylab(label = "Склонность к здоровьесбережению")+
  xlab(label = "Возраст")
# Добавление тренда, например, линейного
ggplot(data = base, mapping = aes(y = zdr_pov, x = vozr))+
  geom_point(mapping = aes(colour = ind_pol))+
  geom_smooth(method = lm)+
  ylab(label = "Склонность к здоровьесбережению")+
  xlab(label = "Возраст")
# Соты
ggplot(base, aes(y = zdr_pov, x = vozr)) +
  geom_hex()
# Добавление панелей
ggplot(data = base, mapping = aes(y = zdr_pov, x = vozr, colour = ind_pol)) +
  geom_point()+
  facet_wrap(~ind_pol) +
  ylab(label = "Склонность к здоровьесбережению")+
  xlab(label = "Возраст")

ggplot(data = base, mapping = aes(y = zdr_pov, x = vozr, colour = ind_pol)) +
  geom_point()+
  geom_smooth(method = lm)+
  facet_wrap(~np) +
  ylab(label = "Склонность к здоровьесбережению")+
  xlab(label = "Возраст")

# Связь между количественным и качественным показателями
# Каждая геометрия использует собственный набор данных
ggplot()+
  geom_density(data = subset(base, ind_pol == "мужской"), mapping = aes(x = zdr_pov), colour = "blue", fill = "blue", alpha = 0.1) +
  geom_density(data = subset(base, ind_pol == "женский"), mapping = aes(x = zdr_pov), colour = "red", fill = "red", alpha = 0.1) +
  xlab(label = "Склонность к здоровьесбережению")+
  ylab(label = "Плотность")
# Ящики с усиками
ggplot(data = base, mapping = aes(y = zdr_pov, x = ind_pol)) +
  geom_boxplot(alpha = 0.1, size = 1)+
  ylab(label = "Склонность к здоровьесбережению")+
  xlab(label = "Пол")
ggplot(data = base, mapping = aes(y = zdr_pov, x = ind_pol, fill = ind_pol)) +
  geom_boxplot(alpha = 0.3, size = 1)+
  ylab(label = "Склонность к здоровьесбережению")+
  xlab(label = "Пол")
# Виолончели
ggplot(data = base, mapping = aes(y = zdr_pov, x = ind_pol, fill = ind_pol)) +
  geom_violin(alpha = 0.3, size = 1) +
  ylab(label = "Склонность к здоровьесбережению") +
  xlab(label = "Пол")
# Гребни
ggplot(data = base, mapping = aes(x = zdr_pov, y = ind_pol, fill = ind_pol)) +
  geom_density_ridges() +
  ylab(label = "Склонность к здоровьесбережению") +
  xlab(label = "Пол")

ggplot(data = base, mapping = aes(x = zdr_pov, y = ind_pol, fill = ind_pol)) +
  geom_density_ridges() +
  facet_wrap(~np) +
  ylab(label = "Склонность к здоровьесбережению") +
  xlab(label = "Пол")

# Можно использовать несколько геометрий на одном графике
ggplot(data = base, mapping = aes(y = zdr_pov, x = ind_pol)) +
  geom_violin(colour = "blue", alpha = 0.1, fill = "blue", size = 1, linetype = 1) +
  geom_boxplot(alpha = 0.1, size = 1)+
  ylab(label = "Склонность к здоровьесбережению")+
  xlab(label = "Пол")

# Применение двумерных панелей и нескольких геометрий

ggplot(data = base, mapping = aes(x = zdr_pov)) +
  geom_density(colour = "blue", alpha = 0.1, fill = "blue", size = 1, linetype = 1) +
  facet_grid(cols = vars(vozr_gr), rows = vars(ind_pol))+
  xlab(label = "Склонность к здоровьесбережению")
  
ggplot(data = base, mapping = aes(y = zdr_pov, x = vozr))+
  geom_point(mapping = aes(colour = ind_pol))+
  geom_smooth(method = lm) +
  facet_wrap(~np)+
  ylab(label = "Склонность к здоровьесбережению")+
  xlab(label = "Возраст")+
  labs(colour = "Пол") 

# Связь между двумя качественными переменными

# Графики для качественных переменных  
# Применение группировок
ggplot(data = base) +
  geom_bar(mapping = aes(x = SERelig, group = ind_pol, fill = ind_pol), position = "dodge2") +
  labs(y = "Абсолютная частота")+
  labs(x = "Религиозный статус")+
  labs(fill = "Пол")

ggplot(data = base) +
  geom_bar(mapping = aes(y = SERelig, group = ind_pol, fill = ind_pol), position = "dodge2") +
  labs(y = "Религиозный статус")+
  labs(x = "Абсолютная частота")+
  labs(fill = "Пол")




T <- table(base$SERelig, base$obr)
T
Tprop <- prop.table(T, 2)
Tprop
Tbase <- data.frame(Tprop)
View(Tbase)
Tbase$SERelig <- Tbase$Var1
Tbase$obr <- Tbase$Var2

ggplot(Tbase, aes(SERelig, obr, fill= Freq)) + 
  geom_tile()
base$obr <- factor(base$obr, levels = c("ниже среднего","среднее","высшее"), labels = c("ниже среднего","среднее","высшее"), ordered = TRUE)
summary(base$obr)
# Использование групп
ggplot() +
  geom_col(data = Tbase, mapping = aes(x = SERelig, y = Freq, group = obr, fill = obr), position = "dodge2") +
  labs(y = "Относительная частота")+
  labs(x = "Религиозный статус")+
  labs(fill = "Пол")

# Применение панелей
T2 <- table(base$SERelig, base$ind_pol, base$np)
T2
T2 <- prop.table(T2, margin = c(2,3))
T2
T2base <- data.frame(T2)
View(T2base)
T2base$SERelig <- T2base$Var1
T2base$ind_pol <- T2base$Var2
T2base$np <- T2base$Var3


ggplot() +
  geom_col(data = T2base, mapping = aes(y = SERelig, x = Freq, group = ind_pol, fill = ind_pol), position = "dodge2") +
  labs(x = "Относительная частота")+
  labs(y = "Религиозный статус")+
  labs(fill = "Пол") +
  facet_grid(~np)
  

