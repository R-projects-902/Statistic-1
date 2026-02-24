# 1

setwd("C:/Users/rifa1/Documents/Статистические исследования/Лабораторная 1")
load("Вариант_38_Б23-902_Чоудхури Рифа Тасния.RData")

# 2

unvalid_values <- data.frame(
  Номер_строки = which(rowSums(is.na(FinalData)) > 0),
  Причина = "Пустое значение",
  stringsAsFactors = FALSE
)
add_outlier <- function(unvalid_values, df, column_name){
  Q1 <- quantile(df[[column_name]], 0.25, na.rm = TRUE)
  Q3 <- quantile(df[[column_name]], 0.75, na.rm = TRUE)
  IQR <- Q3 - Q1
  lower_bound <- Q1 - 1.5 * IQR
  upper_bound <- Q3 + 1.5 * IQR
  outlier_rows <- which(df[[column_name]] < lower_bound | df[[column_name]] > upper_bound)
  if (length(outlier_rows) > 0){
    new_rows <- data.frame(Номер_строки = outlier_rows,
                           Причина = paste("Выброс в столбце:", column_name),
                           stringsAsFactors = FALSE)
    unvalid_values <- rbind(unvalid_values, new_rows)
  }
  return(unvalid_values)
}

for (column_name in c(names(FinalData)[1:2], names(FinalData)[5:9])){
  unvalid_values <- add_outlier(unvalid_values, FinalData, column_name)
}
table(FinalData$Education)
table(FinalData$Marital_Status)
new_rows <- data.frame(Номер_строки = which(FinalData[["Marital_Status"]] == "Absurd"),
                       Причина = paste("Абсурд"),
                       stringsAsFactors = FALSE)
unvalid_values <- rbind(unvalid_values, new_rows)
unvalid_values <- unvalid_values[!duplicated(unvalid_values$Номер_строки), ]
FinalData_withoutNa <- na.omit(FinalData)
str(FinalData_withoutNa)
delete_outlier <- function(df, column_name){
  boxplot(df[[column_name]], main = paste("Box with whiskers before removing outliers:", column_name))
  Q1 <- quantile(df[[column_name]], 0.25)
  Q3 <- quantile(df[[column_name]], 0.75)
  IQR <- Q3 - Q1
  lower_bound <- Q1 - 1.5 * IQR
  upper_bound <- Q3 + 1.5 * IQR
  df_filtered <- df[df[[column_name]] >= lower_bound 
                    & df[[column_name]] <= upper_bound, ]
  boxplot(df_filtered[[column_name]], main = paste("Box with whiskers after removing outliers:", column_name))
  return(df_filtered)
}
FinalData_Normal_Values <- FinalData_withoutNa
for (column_name in c(names(FinalData)[1:2], names(FinalData)[5:9])){
  FinalData_Normal_Values <- delete_outlier(FinalData_Normal_Values, column_name)
}
table(FinalData_Normal_Values$Education)
table(FinalData_Normal_Values$Marital_Status)
FinalData_Normal_Values <- FinalData_Normal_Values[FinalData_Normal_Values[["Marital_Status"]] != "Absurd", ]
FinalData_Normal_Values$Marital_Status <- droplevels(FinalData_Normal_Values$Marital_Status)
nrow(unique(FinalData_Normal_Values))

# 3

labels = c("Старше 75", "Пожилые", "Зрелые", "Молодые", "Младше 25")
breaks = c(min(FinalData_Normal_Values$Year_Birth), 1940,  1960, 1980, 1990, max(FinalData_Normal_Values$Year_Birth))
age_table <- data.frame(Группа = labels,
                        Промежутки = paste(breaks[-length(breaks)], breaks[-1], sep = "–"),
                        stringsAsFactors = FALSE)

FinalData_Normal_Values$Age_Group <- cut(
  FinalData_Normal_Values$Year_Birth,
  breaks = breaks,
  labels = labels,
  include.lowest = TRUE
)

income_labels = c("Крайняя нищета", "Нищета", "Малообеспеченные", 
           "Бедные", "Средний класс",
           "Выше среднего", "Обеспеченные", 
           "Состоятельные", "Богатые", "Сверхбогатые")
income_breaks = seq(min(FinalData_Normal_Values$Income), max(FinalData_Normal_Values$Income), length.out = 11)
income_table <- data.frame(Группа = income_labels,
                        Промежутки = paste(income_breaks[-length(income_breaks)], income_breaks[-1], sep = "–"),
                        stringsAsFactors = FALSE)
FinalData_Normal_Values$Income_Group <- cut(
  FinalData_Normal_Values$Income,
  breaks = income_breaks ,
  labels = income_labels,
  include.lowest = TRUE
)

# 4

Индекс_Лайспейреса <- (sum(FinalData_Normal_Values$Price2014*FinalData_Normal_Values$Quantity2015)/
                         sum(FinalData_Normal_Values$Price2014*FinalData_Normal_Values$Quantity2014)) * 100
Индекс_Пааше <- (sum(FinalData_Normal_Values$Price2015*FinalData_Normal_Values$Quantity2015)/
                   sum(FinalData_Normal_Values$Price2015*FinalData_Normal_Values$Quantity2014)) * 100
Индекс_Фишера <- sqrt(Индекс_Лайспейреса*Индекс_Пааше)

# 5

quant_and_price_columns <- names(FinalData_Normal_Values)[6:9]
get_distribution_indicators <- function(column_){
  n = length(column_)
  M = mean(column_)
  median_ <- median(column_)
  standard_deviation <- sd(column_)
  sem = standard_deviation/sqrt(n)
  heom_mean = exp(mean(log(column_)))
  dist_ind <- list(
                   Среднее_арифметическое = M,
                   Стандартная_ошибка_среднего = sem,
                   Среднее_геометрическое = heom_mean,
                   Медиана = median_
                   )
  return(dist_ind)
}
distribution_indicators = list()
for (column_name in quant_and_price_columns){
  distribution_indicators[[column_name]] = get_distribution_indicators(FinalData_Normal_Values[[column_name]])

}

# 6

get_variation_indicators <- function(column_){
  n = length(column_)
  min_max <- range(column_)
  Q1 <- quantile(column_, 0.25)
  Q3 <- quantile(column_, 0.75)
  IQR <- Q3 - Q1
  standard_deviation <- sd(column_)
  variation <- var(column_)
  SEV <- (standard_deviation^2) * sqrt(2/(n-1))
  SESD <- (1/(2 * standard_deviation)) * SEV
  V <- (standard_deviation / abs(mean(column_))) * 100
  var_ind = list(
    Размах = min_max[2] - min_max[1],
    Межквартильный_разброс = as.numeric(IQR),
    Стандартное_отклонение = standard_deviation,
    Дисперсия = variation,
    Стандартная_ошибка_дисперсии = SEV,
    Стандартная_ошибка_стандартного_отклонения = SESD,
    Коэффициент_вариации = V 
  )
  return(var_ind)
}
variation_indicators = list()
for (column_name in quant_and_price_columns){
  variation_indicators[[column_name]] = get_variation_indicators(FinalData_Normal_Values[[column_name]])
}

# 7

library(e1071)
get_character_of_distribution <- function(column_){
  n = length(column_)
  var_ind = list(
    Коэффициент_асимметрии = skewness(column_),
    Коэффициент_эксцесса = kurtosis(column_),
    Квартильный_коэффициент_дифференциации = 
      as.numeric(quantile(column_, 0.75) / quantile(column_, 0.25)),
    Децильный_коэффициент_дифференциации = 
      as.numeric(quantile(column_, 0.9) / quantile(column_, 0.1))
  )
  return(var_ind)
}
character_of_distribution = list()
for (column_name in quant_and_price_columns){
  character_of_distribution[[column_name]] = get_character_of_distribution(FinalData_Normal_Values[[column_name]])
}

# 8

income_labels = c("Крайняя\nнищета", "Нищета", "Малообес-\nпеченные", 
           "Бедные", "Средний\nкласс",
           "Выше\nсреднего", "Обеспе-\nченные", 
           "Состоя-\nтельные", "Богатые", "Сверх-\nбогатые")
barplot(table(FinalData_Normal_Values$Income_Group), 
        main = "Столбчатая диаграмма дохода",
        ylab = "Количество",
        xlab = "Группа по доходу",
        cex.names = 0.8,
        names.arg = income_labels
        )
barplot(table(FinalData_Normal_Values$Age_Group), 
        main = "Столбчатая диаграмма возраста",
        names.arg = labels,
        ylab = "Количество",
        xlab = "Возрастная группа",
        cex.names = 0.8,
)
barplot(table(FinalData_Normal_Values$Marital_Status), 
        main = "Bar chart of marital status",
        ylab = "Quantity",
        xlab = "Marital status"
)
barplot(table(FinalData_Normal_Values$Education), 
        main = "Bar chart of educational attainment",
        ylab = "Quantity",
        xlab = "Educational attainment"
)

# 9

boxplot(FinalData_Normal_Values$Price2014,
        FinalData_Normal_Values$Price2015,
        names = c("Цена 2014", "Цена 2015"),
        main = "Диаграмма размаха средней стоимости купленной позиции",
        ylab = "Цена")

boxplot(FinalData_Normal_Values$Quantity2014,
        FinalData_Normal_Values$Quantity2015,
        names = c("Количество 2014", "Количество 2015"),
        main = "Диаграмма размаха количества купленных позиций",
        ylab = "Количество")

#10

library(ggplot2)
library(tidyverse)

Price_Quntity_Table = pivot_longer(FinalData_Normal_Values,
             cols = c(Price2014, Quantity2014, Price2015, Quantity2015),
             names_to = c(".value", "Year"),
             names_pattern = "(.*)(2014|2015)")

ggplot(Price_Quntity_Table, aes(x = Quantity, y = Price, 
                                color = Year)) + 
  geom_point(size = 2, alpha = 0.7) +
  labs(
    title = "Диаграмма рассеивания: зависимость цены от количества (2014–2015 гг.)",
    x = "Количество",
    y = "Средняя стоимость",
    color = "Год"
  )
 
# 11

library(dplyr)

group_summary <- FinalData_Normal_Values %>%
  group_by(Age_Group, Income_Group, Marital_Status, Education) %>%
  summarise(Count = n()) %>%
  arrange(desc(Count))

top5_groups <- head(group_summary, 5)

top5_data <- inner_join(top5_groups,  Price_Quntity_Table, 
             by = c("Age_Group", "Income_Group", "Marital_Status", "Education"))

attach(top5_data)
top5_data$Group <- paste(Age_Group, Income_Group, Marital_Status, Education, sep = ", ")
detach(top5_data)
ggplot(top5_data, aes(x = Quantity, y = Price, color = Group)) + 
  geom_point(size = 2, alpha = 0.7) +
  facet_wrap(~Year) + 
  labs(
    title = "Диаграмма рассеивания: зависимость цены от количества по разным группам",
    x = "Количество",
    y = "Средняя стоимость",
    color = "Группа потребителей"
  )
table(unvalid_values$Причина)
