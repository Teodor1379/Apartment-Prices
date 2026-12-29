packages    <- c("UsingR", "qqplotr", "gplots", "ggplot2", "ggpubr", "corrplot", "nortest", "VGAM", "DescTools")
installed   <- setdiff(packages, row.names(installed.packages()))

if (length(installed) > 0) {
    for (package in installed) {
        install.packages(package)
    }
}

lapply(X = packages, FUN = library, character.only = TRUE)



dataDF <- data.frame(
        prices = c(
            91800,  180000, 92000,  102900, 106800, 114900, 115000, 119000, 123000, 154990, 
            150000, 155000, 175000, 188000, 206000, 195000, 235000, 345000, 349900, 350000,
            243000, 350000, 535000, 549000, 576900, 221900, 385000, 435000, 632000, 1400000,
            151500, 67000,  139000, 61000,  159000, 225000, 225000, 194913, 245000, 250000,
            225000, 249900, 264000, 265000, 270000, 349300, 350000, 410000, 450000, 466000,
            429000, 755000, 960000, 1500000, 650000, 650000, 1000000, 1650000, 325000, 980000,
            101600, 116000, 121900, 151500, 189000, 100000, 135000, 135290, 139000, 143000,
            188000, 199990, 200000, 205000, 212000, 220000, 313000, 334990, 345000, 380000,
            571550, 620000, 645960, 244900, 334600, 334990, 239400, 470000, 530000, 620000
        ),
        types = c(
            rep("1 Rooms", 5), rep("2 Rooms", 5), rep("3 Rooms", 5), rep("4 Rooms", 5),
            rep("M Rooms", 5), rep("H Rooms", 5), rep("1 Rooms", 5), rep("2 Rooms", 5),
            rep("3 Rooms", 5), rep("4 Rooms", 5), rep("M Rooms", 5), rep("H Rooms", 5),
            rep("1 Rooms", 5), rep("2 Rooms", 5), rep("3 Rooms", 5), rep("4 Rooms", 5),
            rep("M Rooms", 5), rep("H Rooms", 5)
        ),
        districts = c(rep("Centre", 30), rep("Lozenec", 30), rep("Manastirski Livadi", 30)),
        areas = c(
            34, 45, 49, 36, 35, 41, 42, 41, 56, 45,
            88, 92, 72, 61, 96, 110, 105, 148, 90, 114,
            100, 144, 124, 140, 154, 97, 150, 155, 243,
            284, 49, 26, 51, 30, 55, 78, 67, 72, 70, 80,
            84, 92, 65, 84, 60, 99, 114, 110, 150, 140,
            140, 230, 285, 367, 132, 286, 400, 192, 120, 320,
            45, 41, 46, 65, 49, 63, 65, 56, 63, 66,
            90, 80, 81, 82, 105, 126, 165, 219, 186, 177,
            194, 252, 215, 136, 166, 219, 120, 309, 230, 150
        ),
        dates = as.Date(
            c(
                "2025-01-27", "2025-01-13", "2025-01-20", "2025-01-21", "2025-01-24",
                "2025-01-27", "2025-01-15", "2025-01-08", "2025-01-28", "2025-01-29",
                "2025-01-31", "2025-01-31", "2025-01-27", "2025-01-17", "2025-01-26",
                "2025-01-14", "2025-01-20", "2025-01-20", "2025-01-28", "2025-01-20",
                "2024-12-11", "2025-01-20", "2024-12-05", "2025-01-27", "2025-01-15",
                "2025-01-27", "2025-01-30", "2025-01-31", "2025-01-28", "2025-01-31",
                "2025-01-31", "2025-01-13", "2024-12-17", "2025-01-24", "2024-11-26",
                "2025-01-27", "2025-01-30", "2025-01-28", "2025-01-30", "2025-01-22",
                "2025-01-31", "2025-01-27", "2025-01-27", "2025-01-29", "2025-01-31",
                "2024-12-03", "2025-01-24", "2025-12-05", "2025-01-10", "2025-01-17",
                "2025-01-23", "2025-01-10", "2025-01-19", "2025-01-28", "2025-01-06",
                "2025-01-06", "2025-01-30", "2025-01-31", "2025-01-10", "2025-01-06",
                "2025-01-24", "2025-01-22", "2025-01-28", "2025-01-13", "2025-01-10",
                "2025-01-30", "2025-01-15", "2024-12-02", "2024-12-02", "2025-01-10",
                "2025-01-24", "2025-01-24", "2025-01-28", "2025-01-26", "2025-01-10",
                "2025-01-06", "2025-01-08", "2025-01-23", "2025-01-15", "2025-01-22",
                "2025-01-11", "2025-01-14", "2025-01-23", "2025-01-30", "2025-01-10",
                "2025-01-14", "2024-09-16", "2025-01-16", "2025-01-24", "2025-01-31"
                )
            )
)


dataTableTypes      <- table(dataDF$types       )
dataTableDistricts  <- table(dataDF$districts   )

print(dataTableTypes    )
print(dataTableDistricts)

round(prop.table(dataTableTypes     )   * 100, 2)
round(prop.table(dataTableDistricts )   * 100, 2)
 

dataPrices = data.frame(
    "1 Rooms" = dataDF$prices[which(dataDF$types == "1 Rooms")],
    "2 Rooms" = dataDF$prices[which(dataDF$types == "2 Rooms")],
    "3 Rooms" = dataDF$prices[which(dataDF$types == "3 Rooms")],
    "4 Rooms" = dataDF$prices[which(dataDF$types == "4 Rooms")],
    "M Rooms" = dataDF$prices[which(dataDF$types == "M Rooms")],
    "H Rooms" = dataDF$prices[which(dataDF$types == "H Rooms")]
)

dataAreas = data.frame(
    "1 Rooms" = dataDF$areas[which(dataDF$types == "1 Rooms")],
    "2 Rooms" = dataDF$areas[which(dataDF$types == "2 Rooms")],
    "3 Rooms" = dataDF$areas[which(dataDF$types == "3 Rooms")],
    "4 Rooms" = dataDF$areas[which(dataDF$types == "4 Rooms")],
    "M Rooms" = dataDF$areas[which(dataDF$types == "M Rooms")],
    "H Rooms" = dataDF$areas[which(dataDF$types == "H Rooms")]
)

dataDates = data.frame(
    "1 Rooms" = dataDF$dates[which(dataDF$types == "1 Rooms")],
    "2 Rooms" = dataDF$dates[which(dataDF$types == "2 Rooms")],
    "3 Rooms" = dataDF$dates[which(dataDF$types == "3 Rooms")],
    "4 Rooms" = dataDF$dates[which(dataDF$types == "4 Rooms")],
    "M Rooms" = dataDF$dates[which(dataDF$types == "M Rooms")],
    "H Rooms" = dataDF$dates[which(dataDF$types == "H Rooms")]
)

helperDF = data.frame(
    prices      = dataDF$prices,
    types       = dataDF$types,
    districts   = dataDF$districts,
    areas       = dataDF$areas,
    dates       = dataDF$dates
)

helperDF[c("dates")] <- lapply(helperDF[c("dates")], FUN = as.numeric)


# Оценка на центъра на разпределение

# Средна Стойност - Очакване

print(paste("Mean Price Value is: ",    mean(dataDF$prices  )))
print(paste("Mean Area  Value is: ",    mean(dataDF$areas   )))
print(paste("Mean Date  Value is: ",    mean(dataDF$dates   )))

print(paste0("Mean Prices    Values are: ",  apply(dataPrices,  2, mean)))
print(paste0("Mean Areas     Values are: ",  apply(dataAreas,   2, mean)))

# Медиана

print(paste("Median Price   Value is: ",    median(dataDF$prices  )))
print(paste("Median Area    Value is: ",    median(dataDF$areas   )))
print(paste("Median Date    Value is: ",    median(dataDF$dates   )))

print(paste0("Median Prices Values  are: ", apply(dataPrices,   2, median)))
print(paste0("Median Areas  Values  are: ", apply(dataAreas,    2, median)))
print(paste0("Median Dates  Values  are: ", apply(dataDates,    2, median)))

# Мода

print(paste("Mode Price Value is: ",    Mode(dataDF$prices  )))
print(paste("Mode Area  Value is: ",    Mode(dataDF$areas   )))
print(paste("Mode Date  Value is: ",    Mode(dataDF$dates   )))

print(paste0("Mode Prices   Values are: ",  apply(dataPrices,   2,  Mode)))
print(paste0("Mode Areas    Values are: ",  apply(dataAreas,    2,  Mode)))
print(paste0("Mode Dates    Values are: ",  apply(dataDates,    2,  Mode)))

# Минимални Стойности

print(paste("MIN Price  Value is: ",    min(dataDF$price)))
print(paste("MIN Area   Value is: ",    min(dataDF$area )))
print(paste("MIN Date   Value is: ",    min(dataDF$dates)))

print(paste0("MIN Prices    Values are: ",  apply(dataPrices,   2,  min)))
print(paste0("MIN Areas     Values are: ",  apply(dataAreas,    2,  min)))
print(paste0("MIN Dates     Values are: ",  apply(dataDates,    2,  min)))

# Максимални Стойности

print(paste("MAX Price  Value is: ",    max(dataDF$price)))
print(paste("MAX Area   Value is: ",    max(dataDF$area )))
print(paste("MAX Date   Value is: ",    max(dataDF$dates)))

print(paste0("MAX Prices    Values are: ",  apply(dataPrices,   2,  max)))
print(paste0("MAX Areas     Values are: ",  apply(dataAreas,    2,  max)))
print(paste0("MAX Dates     Values are: ",  apply(dataDates,    2,  max)))

# Описателна Статистика

        summary(dataDF$price)
        summary(dataDF$area )
as.Date(summary(dataDF$dates))

        quantile(dataDF$price,              prob = seq(0.1, 0.9, by = 0.1))
        quantile(dataDF$area,               prob = seq(0.1, 0.9, by = 0.1))
as.Date(quantile(as.numeric(dataDF$dates),  prob = seq(0.1, 0.9, by = 0.1)))


# Оценка на вариацията на разпределение

range <- function(x) {
    max(x) - min(x)
}

# Обхват

print(paste("Range Price    Value is: ",    range(dataDF$price  )))
print(paste("Range Area     Value is: ",    range(dataDF$area   )))
print(paste("Range Date     Value is: ",    range(dataDF$date   )))

print(paste0("Range Prices  Values are: ",  apply(dataPrices,   2,  range)))
print(paste0("Range Areas   Values are: ",  apply(dataAreas,    2,  range)))



# Стандартно отклонение

print(paste("Var Price  Value is: ",    var(dataDF$price    )))
print(paste("Var Area   Value is: ",    var(dataDF$area     )))
print(paste("Var Date   Value is: ",    var(dataDF$date     )))

print(paste0("Var Prices    Values are: ",  apply(dataPrices,   2,  var)))
print(paste0("Var Areas     Values are: ",  apply(dataAreas,    2,  var)))

# Дисперсия

print(paste("SD Price   Value is: ",    sd(dataDF$price )))
print(paste("SD Area    Value is: ",    sd(dataDF$area  )))
print(paste("SD Date    Value is: ",    sd(dataDF$date  )))

print(paste0("SD Prices Values are: ",  apply(dataPrices,   2,  sd)))
print(paste0("SD Areas  Values are: ",  apply(dataAreas,    2,  sd)))


# Графика на разпределението

meanPrices  =   mean(dataDF$prices)
meanAreas   =   mean(dataDF$area  )
meanDates   =   mean(dataDF$dates )

sdPrices    =   sd(dataDF$prices)
sdAreas     =   sd(dataDF$areas )
sdDates     =   sd(dataDF$dates )

for (i in seq(from = 1, to = 3, by = 1)) {
    par(mfrow = c(1, 2))

    group   <- c()
    name    <- ""

    if      (i == 1)    { group <-              dataDF$prices;      name <- "Prices";   }
    else if (i == 2)    { group <-              dataDF$areas;       name <- "Areas";    }
    else if (i == 3)    { group <- as.numeric(  dataDF$dates);      name <- "Dates";    }

    meanValue   <- mean(group)
    sdValue     <- sd(group)

    plot(density(group), lwd = 2, main = name, xlab = "Distribution", ylab = name, col = "blue")
    abline(v = c(meanValue - 3 * sdValue, meanValue, meanValue + 3 * sdValue), lwd = 2, col = c("black", "red", "black"))
}


# Interquartile Range и MAD

print(paste("IQR Price  Value is: ",    IQR(dataDF$prices   )))
print(paste("IQR Areas  Value is: ",    IQR(dataDF$areas    )))
print(paste("IQR Dates  Value is: ",    IQR(dataDF$dates    )))

print(paste0("IQR Prices    Values are: ",  apply(dataPrices,   2,  IQR)))
print(paste0("IQR Areas     Values are: ",  apply(dataAreas,    2,  IQR)))

print(paste("MAD Price  Value is: ",    mad(dataDF$prices   )))
print(paste("MAD Areas  Value is: ",    mad(dataDF$areas    )))
print(paste("MAD Dates  Value is: ",    mad(dataDF$dates    )))

print(paste0("MAD Prices    Values are: ",  apply(dataPrices,   2,  mad)))
print(paste0("MAD Areas     Values are: ",  apply(dataAreas,    2,  mad)))


# Графично представяне на разпределението

# Barplot of Types
barplot(prop.table(table(dataDF$types)), col = "red", main = "Types")

# Histogram by Criteria

for (i in seq(from = 1, to = 3, by = 1)) {
    criteria    <-  c()
    name        <-  ""

    if      (i == 1)    { criteria <-           dataDF$prices;  name <- "Prices";   }
    else if (i == 2)    { criteria <-           dataDF$areas;   name <- "Areas";    }
    else if (i == 3)    { criteria <- as.numeric(dataDF$dates); name <- "Dates";    }

    hist(criteria, main = paste(name, "Histogram Frequency"),   xlab = name, ylab = "Frequency", col = "green", breaks = 20 )
    hist(criteria, main = paste(name, "Histogram Probability"), xlab = name, ylab = "Frequency", col = "blue",  prob = T    )
}

# Boxplot

for (i in seq(from = 1, to = 3, by = 1)) {
    criteria    <- c()
    name        <- ""

    if      (i == 1)    { criteria <-           dataDF$prices;  name <- "Prices";   }
    else if (i == 2)    { criteria <-           dataDF$areas;   name <- "Areas";    }
    else if (i == 3)    { criteria <- as.numeric(dataDF$dates); name <- "Dates";    }

    par(mfrow = c(1, 2))
    boxplotObject <- boxplot(criteria, horizontal = T, col = "palevioletred", main = paste("Boxplot ", name), xlab = name)
    par(mfrow = c(1, 1))

    summary(criteria)
    print(boxplotObject)
}


# Shapiro Test

shapiro.test(dataDF$prices  )   # p-value < 0.05    =>  Not normal distributed. 
shapiro.test(dataDF$areas   )   # p-value < 0.05    =>  Not normal distributed.
shapiro.test(helperDF$dates )   # p-value < 0.05    =>  Not normal distributed.

result1 <- apply(dataPrices,    2, shapiro.test)    # min(0.7665, 0.02031, 0.3447, 0.1778, 0.0136, 0.02242  )   = 0.0136 < 0.05 => Not normal distributed.
result2 <- apply(dataAreas,     2, shapiro.test)    # min(0.8829, 0.1897, 0.5419, 0.233, 0.04024, 0.5393    )   = 0.0403 < 0.05 => Nor normal distributed. 


# Многомерен Анализ

# Връзка 1

boxplot(dataDF$prices ~ dataDF$types, xlab = "Prices", ylab = "Types", horizontal = TRUE, col = "blue")

ggplot(
    data.frame(dataDF$types, dataDF$prices),
    aes(x = dataDF$types, y = dataDF$prices, fill = dataDF$types)
) + geom_violin(trim = FALSE) + coord_flip() +
    stat_summary(fun.data = mean_sdl, geom = "pointrange", color = "black") + labs(x = "Types", y = "Prices") + ggtitle(label = "Violin Plot")


# Връзка 2

plot(dataDF$prices, dataDF$areas,           xlab = "Prices", ylab = "Areas")
plot(log(dataDF$prices), log(dataDF$areas), xlab = "Prices", ylab = "Areas")

rhoPA <- round(cor(dataDF$areas, dataDF$prices), 3)     # 0.816 => Strong Correlation

plot(dataDF$prices, dataDF$areas, main = "Datagram", pch = 20, cex = 0.85)
abline(lm(dataDF$prices ~ dataDF$areas), col = "forestgreen", lwd = 2, lty = 4)
legend("topleft",
    legend = c(
        paste0("Pearson's RHO: ",   round(cor(dataDF$areas, dataDF$prices, method = "pearson"),     2)),
        paste0("Spearman's RHO: ",  round(cor(dataDF$areas, dataDF$prices, method = "spearman"),    2)),
        paste0("Kendall's RHO: ",   round(cor(dataDF$areas, dataDF$prices, method = "kendall"),     2))
    )
)

summary(lm(dataDF$areas ~ dataDF$prices))


# Връзка 3

plot(dataDF$prices, dataDF$dates, xlab = "Prices", ylab = "Dates")

rhoPD <- round(cor(helperDF$dates , dataDF$prices), 3)    # 0.068 => Weak Correlation

plot(dataDF$prices, dataDF$dates, main = "Datagram", pch = 20, cex = 0.85)
abline(lm(dataDF$prices ~ dataDF$dates), col = "forestgreen", lwd = 2, lty = 4)
legend("topleft",
    legend = c(
        paste0("Pearson's RHO: ",   round(cor(helperDF$dates, dataDF$prices, method = "pearson"),     2)),
        paste0("Spearman's RHO: ",  round(cor(helperDF$dates, dataDF$prices, method = "spearman"),    2)),
        paste0("Kendall's RHO: ",   round(cor(helperDF$dates, dataDF$prices, method = "kendall"),     2))
    )
)

summary(lm(as.numeric(dataDF$dates) ~ dataDF$prices))


# Връзка 4

corrplot(corr = cor(helperDF[, c("prices", "areas", "dates")]))


# Проверка на хипотези
alpha <- 0.05

# Случай 1
# H0 : MEAN(x) == 250000
# H1 : MEAN(x) != 250000

wilcox.test(x = dataDF$prices, alternative = "two.sided", mu = 250000)


# Случай 2
# H0: MEAN(Center) - Mean(Lozenec) == 0
# H1: MEAN(Center) - Mean(Lozenec) != 0

wilcox.test(
    x = dataDF$prices[which(dataDF$district == "Centre")],
    y = dataDF$prices[which(dataDF$district == "Lozenec")]
)

# Случай 3

kruskal.test(
    formula = areas ~ dates,
    data = dataDF
)



# Линейни Модели

modelPA <- lm(dataDF$prices ~ dataDF$areas)
modelPD <- lm(dataDF$prices ~ dataDF$dates)

summary(modelPA)
summary(modelPD)

helperDF1 = data.frame(prices = log(helperDF$prices), areas = log(helperDF$areas))
helperDF2 = data.frame(prices = log(helperDF$prices), dates = log(helperDF$dates))

modelPA.predictions <- predict(object = modelPA, newdata = helperDF1)
modelPD.predictions <- predict(object = modelPD, newdata = helperDF2)

plot(modelPA.predictions, helperDF1$prices)

residuals1 <- residuals(object = modelPA)
residuals2 <- residuals(object = modelPD)

print(paste("Multiple R2 Squared Model Prices-Areas: ", summary(modelPA)$r.squared))
print(paste("Multiple R2 Squared Model Prices-Areas: ", summary(modelPD)$r.squared))


# Диагностика

plot(modelPA.predictions, residuals1)
abline(h = 0, col = "forestgreen", lwd = 2)

alpha1 <- 0.05
alpha2 <- 0.01

(k1 <- abs(qnorm(alpha1 / 2)))
(k2 <- abs(qnorm(alpha2 / 2)))

abline(
    h = round(k1, 2) * c(-1, 1) * round(sd(residuals1, 2)),
    col = "red", lwd = 2, lty = 4
)

abline(
    h = round(k2, 2) * c(-1, 1) * round(sd(residuals2, 2)),
    col = "purple", lwd = 2, lty = 4
)

lmtest::bptest(modelPA)     # p-value = 0.008446    => Хетероскедастичност
lmtest::dwtest(modelPA)     # p-value = 0.09913     => Няма автокорелация.
shapiro.test(residuals1)    # p-value -> 0         => Няма норм. разпред.
