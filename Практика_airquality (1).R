#Датасет
df <- airquality
View(df)
dim(df)

# Количество пропусков
colSums(is.na(df))

# В процентах
percent <- round(colMeans(is.na(df)) * 100, 1)

percent_text <- paste0(percent, "%")
names(percent_text) <- names(percent)

print(percent_text, quote = FALSE)



#1. удаление строк с пропусками (Listwise Deletion)

df_listwise <- na.omit(df)
nrow(df)
nrow(df_listwise)
nrow(df) - nrow(df_listwise)

#Проверка пропусков
colSums(is.na(df_listwise))

# Сравнение Ozone до и после удаления
comparison_ozone <- rbind(
  Before = c(
    n = sum(!is.na(df$Ozone)),
    mean = mean(df$Ozone, na.rm = TRUE),
    median = median(df$Ozone, na.rm = TRUE),
    sd = sd(df$Ozone, na.rm = TRUE)
  ),
  After = c(
    n = sum(!is.na(df_listwise$Ozone)),
    mean = mean(df_listwise$Ozone),
    median = median(df_listwise$Ozone),
    sd = sd(df_listwise$Ozone)
  )
)
round(comparison_ozone, 2)


#2. Удаление столбцов
df_columns <- df[, names(df) != "Ozone"]
dim(df)
dim(df_columns)
colSums(is.na(df_columns))
  
#Сравнение характеристик
comparison_solar <- rbind(
  Before = c(
    n = sum(!is.na(df$Solar.R)),
    mean = mean(df$Solar.R, na.rm = TRUE),
    median = median(df$Solar.R, na.rm = TRUE),
    sd = sd(df$Solar.R, na.rm = TRUE)
),
  After = c(
    n = sum(!is.na(df_columns$Solar.R)),
    mean = mean(df_columns$Solar.R, na.rm = TRUE),
    median = median(df_columns$Solar.R, na.rm = TRUE),
    sd = sd(df_columns$Solar.R, na.rm = TRUE)
  )
)
  
round(comparison_solar, 2)
  
  
  
  
#3. Парное исключение наблюдений (Pairwise Deletion)
vars <- c("Ozone", "Solar.R", "Wind", "Temp")
  
cor_pairwise <- cor(
  df[vars],
  use = "pairwise.complete.obs"
)
  
round(cor_pairwise, 3)
# Количество полных наблюдений для трёх выбранных пар
pair_sizes <- c(
  Ozone_Temp = sum(complete.cases(df[c("Ozone", "Temp")])),
  Ozone_Solar = sum(complete.cases(df[c("Ozone", "Solar.R")])),
  Wind_Temp = sum(complete.cases(df[c("Wind", "Temp")]))
)

pair_sizes
# Корреляции после удаления всех неполных строк
cor_listwise <- cor(df_listwise[vars])

round(cor_listwise, 3)

# Пропуски Ozone по месяцам
with(df, table(Month, is.na(Ozone)))
