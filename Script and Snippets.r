################################################################
#       1. Цел на изследването: настройки, данни, променливи
################################################################

PACKAGES = c("lmtest", "DescTools", "ggplot2", "corrplot")

for (package in PACKAGES) {
    suppressPackageStartupMessages(library(package, character.only = TRUE))
}

FIGURES     = "Figures"
RESULTS     = c(csv = "Results/Results_001", json = "Results/Results_002")

ALPHA       = 0.05
DPI         = 150
WIDTH       = 10
BLUE        = rgb(0.27, 0.51, 0.71, 0.8)

options(scipen = 8)

dir.create(FIGURES, showWarnings = FALSE)
for (folder in RESULTS) dir.create(folder, showWarnings = FALSE, recursive = TRUE)

SAVE_PLOT <- function(name, height, layout, expr) {
    png(file.path(FIGURES, paste0(name, ".png")),
        width = WIDTH, height = height, units = "in", res = DPI)
    par(mfrow = layout)
    par(mar = c(4, 4, 2, 1), cex = 0.8)
    expr
    invisible(dev.off())
}

SAVE_TABLE <- function(table, name) {
    write.csv(table, file.path(RESULTS["csv"], paste0(name, ".csv")))
}

SAVE_VALUES <- function(values, name) {
    items <- paste0("    \"", names(values), "\": ", sapply(values, function(v) {
        if (is.character(v)) paste0("\"", v, "\"") else format(v, digits = 10)
    }))

    writeLines(c("{", paste(items, collapse = ",\n"), "}"),
               file.path(RESULTS["json"], paste0(name, ".json")))
}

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
                "2024-12-03", "2025-01-24", "2024-12-05", "2025-01-10", "2025-01-17",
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

TYPES       = c("1 Rooms", "2 Rooms", "3 Rooms", "4 Rooms", "M Rooms", "H Rooms")
CONTINUOUS  = c("prices", "areas", "days")

dataDF$types     <- factor(dataDF$types, levels = TYPES)
dataDF$districts <- factor(dataDF$districts)
dataDF$days      <- as.numeric(dataDF$dates - min(dataDF$dates))

cleaning <- list(rows       = nrow(dataDF),
                 missing    = sum(is.na(dataDF)),
                 duplicated = sum(duplicated(dataDF)),
                 first      = format(min(dataDF$dates), "%d.%m.%Y"),
                 last       = format(max(dataDF$dates), "%d.%m.%Y"),
                 january    = sum(dataDF$dates >= as.Date("2025-01-01")))

print(unlist(cleaning))
SAVE_VALUES(cleaning, "Results_001")

print(table(dataDF$types, dataDF$districts))



################################################################
#       2. Едномерен анализ
################################################################

center <- t(sapply(dataDF[CONTINUOUS], function(x) {
    c(Mean   = mean(x),     Median = median(x),
      Mode   = Mode(x)[1],  Min    = min(x),
      Q1     = unname(quantile(x, 0.25)),
      Q3     = unname(quantile(x, 0.75)),
      Max    = max(x))
}))

variation <- t(sapply(dataDF[CONTINUOUS], function(x) {
    c(Range  = max(x) - min(x),     Var = var(x),
      SD     = sd(x),               IQR = IQR(x),
      MAD    = mad(x))
}))

print(round(center, 2)); print(round(variation, 2))
print(lapply(dataDF[CONTINUOUS], Mode))
print(min(dataDF$dates) + center["days", ])

SAVE_TABLE(center,    "Results_001")
SAVE_TABLE(variation, "Results_002")

SAVE_PLOT("Images_001", 7.2, c(3, 3), {
    for (v in CONTINUOUS) {
        x <- dataDF[[v]]

        plot(density(x), lwd = 2, col = "blue", main = v,
             xlab = "", ylab = "Плътност")
        abline(v = mean(x) + c(-3, 0, 3) * sd(x), lwd = 2,
               col = c("black", "red", "black"))
    }

    for (v in CONTINUOUS) {
        hist(dataDF[[v]], breaks = 20, col = "steelblue", border = "white",
             main = "", xlab = "", ylab = "Честота")
    }

    for (v in CONTINUOUS) {
        boxplot(dataDF[[v]], horizontal = TRUE, col = "palevioletred", xlab = v)
    }
})

normality <- t(sapply(dataDF[CONTINUOUS], function(x) {
    test <- shapiro.test(x)

    c(W = unname(test$statistic), p.value = test$p.value)
}))

print(normality)
SAVE_TABLE(normality, "Results_003")

GROUPS <- function(f) {
    result <- sapply(dataDF[c("prices", "areas")], function(x) tapply(x, dataDF$types, f))
    data.frame(Count = as.vector(table(dataDF$types)), result)
}

groups.mean   <- GROUPS(mean)
groups.median <- GROUPS(median)
groups.sd     <- GROUPS(sd)
groups.iqr    <- GROUPS(IQR)
groups.mad    <- GROUPS(mad)

print(groups.mean); print(groups.median)
print(groups.sd);   print(groups.iqr);   print(groups.mad)

SAVE_TABLE(groups.mean,   "Results_004")
SAVE_TABLE(groups.median, "Results_005")
SAVE_TABLE(groups.sd,     "Results_006")
SAVE_TABLE(groups.iqr,    "Results_007")
SAVE_TABLE(groups.mad,    "Results_008")

SAVE_PLOT("Images_002", 2.4, c(1, 1), {
    barplot(prop.table(table(dataDF$types)), col = "steelblue", border = "white",
            ylim = c(0, 0.2), ylab = "Дял от обявите")
})



################################################################
#       3. Многомерен анализ
################################################################

SAVE_PLOT("Images_003", 3.6, c(1, 1), {
    par(mar = c(4, 6, 1, 1))
    boxplot(prices ~ types, data = dataDF, horizontal = TRUE, las = 1,
            col = "lightblue", xlab = "Цена (евро)", ylab = "")
})

violin <- ggplot(dataDF, aes(x = types, y = prices, fill = types)) +
    geom_violin(trim = FALSE) + coord_flip() +
    stat_summary(fun = mean, geom = "point", color = "black") +
    labs(x = "", y = "Цена (евро)") +
    theme_grey(base_size = 10) + theme(legend.position = "none")

ggsave(file.path(FIGURES, "Images_004.png"), violin,
       width = WIDTH, height = 3.2, dpi = DPI)

NUMERIC      = c("areas", "days")
METHODS      = c(Pearson = "pearson", Spearman = "spearman", Kendall = "kendall")
correlations <- t(sapply(NUMERIC, function(v) {
    sapply(METHODS, function(m) cor(dataDF[[v]], dataDF$prices, method = m))
}))

print(round(correlations, 4))
SAVE_TABLE(correlations, "Results_009")

SCATTER <- function(v, label) {
    plot(dataDF[[v]], dataDF$prices, pch = 20, col = BLUE,
         xlab = label, ylab = "Цена (евро)", main = paste("prices ~", v))
    abline(lm(dataDF$prices ~ dataDF[[v]]), col = "forestgreen", lwd = 2, lty = 4)
    legend("topleft", bty = "n", cex = 0.85,
           legend = paste0(names(METHODS), ": ", round(correlations[v, ], 2)))
}

SAVE_PLOT("Images_005", 3.8, c(1, 2), {
    SCATTER("areas", "Площ (кв. м)")
    plot(log(dataDF$areas), log(dataDF$prices), pch = 20, col = BLUE,
         xlab = "Логаритъм от площта", ylab = "Логаритъм от цената",
         main = "log(prices) и log(areas)")
})

SAVE_PLOT("Images_006", 3.6, c(1, 1), {
    SCATTER("days", "Дни след първата обява")
})

cor.matrix <- cor(dataDF[CONTINUOUS])

print(round(cor.matrix, 3))
SAVE_TABLE(cor.matrix, "Results_010")

SAVE_PLOT("Images_007", 4, c(1, 1), {
    corrplot(corr = cor.matrix, method = "circle", addCoef.col = "black",
             tl.col = "black", mar = c(0, 0, 0, 0))
})



################################################################
#       4. Проверка на хипотези
################################################################

MU = 250000

centre  <- dataDF$prices[dataDF$districts == "Centre"]
lozenec <- dataDF$prices[dataDF$districts == "Lozenec"]

SHAPIRO <- function(x) shapiro.test(x)$p.value

checks  <- c(Centre = SHAPIRO(centre), Lozenec = SHAPIRO(lozenec),
             tapply(dataDF$prices, dataDF$types, SHAPIRO))

print(checks)
SAVE_TABLE(data.frame(Count   = c(length(centre), length(lozenec), table(dataDF$types)),
                      p.value = checks), "Results_011")

H1 <- wilcox.test(x = dataDF$prices, alternative = "two.sided", mu = MU)
H2 <- wilcox.test(x = centre, y = lozenec, alternative = "two.sided", exact = FALSE)
H3 <- kruskal.test(prices ~ types, data = dataDF)

print(H1); print(H2); print(H3)

N  = sum(dataDF$prices != MU)
N1 = length(centre)
N2 = length(lozenec)

Z1 = sign(H1$statistic - N * (N + 1) / 4) * qnorm(H1$p.value / 2, lower.tail = FALSE)
Z2 = sign(H2$statistic - N1 * N2 / 2) * qnorm(H2$p.value / 2, lower.tail = FALSE)

hypotheses <- data.frame(
    Test      = c("Wilcoxon", "Wilcoxon", "Kruskal-Wallis"),
    Statistic = c(H1$statistic, H2$statistic, H3$statistic),
    p.value   = c(H1$p.value, H2$p.value, H3$p.value),
    row.names = c("H1", "H2", "H3"))

print(hypotheses)
SAVE_TABLE(hypotheses, "Results_012")

districts <- data.frame(
    Count  = as.vector(table(dataDF$districts)),
    Mean   = as.vector(tapply(dataDF$prices, dataDF$districts, mean)),
    Median = as.vector(tapply(dataDF$prices, dataDF$districts, median)),
    row.names = levels(dataDF$districts))

print(districts)
SAVE_TABLE(districts, "Results_013")

SAVE_VALUES(list(mu       = MU,
                 z1       = unname(Z1),
                 z2       = unname(Z2),
                 z.crit   = qnorm(1 - ALPHA / 2),
                 chi.df   = unname(H3$parameter),
                 chi.crit = qchisq(1 - ALPHA, H3$parameter)), "Results_002")



################################################################
#       5. Линейни модели и избор на по-добрия
################################################################

modelPA <- lm(prices ~ areas, data = dataDF)
modelPD <- lm(prices ~ days,  data = dataDF)

MODELS  <- list(modelPA = modelPA, modelPD = modelPD)

print(lapply(MODELS, summary))

estimates <- data.frame(t(sapply(MODELS, function(m) {
    slope    <- summary(m)$coefficients[2, ]
    interval <- confint(m, level = 1 - ALPHA)[2, ]

    c(Intercept = coef(m)[[1]],     Slope   = slope[[1]],
      Std.Error = slope[[2]],       t       = slope[[3]],
      p.value   = slope[[4]],       Lower   = interval[[1]],
      Upper     = interval[[2]])
})))

print(estimates)
SAVE_TABLE(estimates, "Results_014")

comparison <- data.frame(
    Variable = sapply(MODELS, function(m) names(coef(m))[2]),
    R2       = sapply(MODELS, function(m) summary(m)$r.squared),
    R2.adj   = sapply(MODELS, function(m) summary(m)$adj.r.squared),
    MAE      = sapply(MODELS, function(m) mean(abs(residuals(m)))),
    p.value  = estimates$p.value)

SIGNIFICANT         <- comparison$p.value < ALPHA
BEST_NAME           <- names(MODELS)[SIGNIFICANT][which.max(comparison$R2.adj[SIGNIFICANT])]
BEST                <- MODELS[[BEST_NAME]]
comparison$Selected <- names(MODELS) == BEST_NAME

print(comparison)
SAVE_TABLE(comparison, "Results_015")

dataDF$predicted <- predict(BEST, newdata = dataDF)
dataDF$error     <- residuals(BEST)

SAVE_PLOT("Images_008", 3.8, c(1, 1), {
    plot(dataDF$predicted, dataDF$prices, pch = 20, col = BLUE,
         xlab = "Цена от модела (евро)", ylab = "Цена от обявата (евро)")
    abline(a = 0, b = 1, col = "red", lwd = 2)
})

errors.types <- data.frame(
    Count  = as.vector(table(dataDF$types)),
    Prices = as.vector(tapply(dataDF$prices, dataDF$types, mean)),
    Bias   = as.vector(tapply(dataDF$error, dataDF$types, mean)),
    MAE    = as.vector(tapply(abs(dataDF$error), dataDF$types, mean)),
    row.names = TYPES)

print(errors.types)
SAVE_TABLE(errors.types, "Results_016")

largest <- dataDF[order(-abs(dataDF$error))[1:5],
                  c("types", "districts", "areas", "prices", "predicted", "error")]

print(largest)
SAVE_TABLE(largest, "Results_017")

SAVE_VALUES(list(best = BEST_NAME, mae = mean(abs(dataDF$error))), "Results_003")



################################################################
#       6. Диагностика на моделите
################################################################

diagnostics <- t(sapply(MODELS, function(m) {
    sw <- shapiro.test(residuals(m))
    bp <- bptest(m)
    dw <- dwtest(m)

    c(SW   = unname(sw$statistic), SW.p = sw$p.value,
      BP   = unname(bp$statistic), BP.p = unname(bp$p.value),
      DW   = unname(dw$statistic), DW.p = dw$p.value)
}))

print(round(diagnostics, 4))
SAVE_TABLE(diagnostics, "Results_018")

K1 = qnorm(1 - 0.05 / 2)
K2 = qnorm(1 - 0.01 / 2)

SAVE_PLOT("Images_009", 6.4, c(2, 2), {
    for (name in names(MODELS)) {
        e <- residuals(MODELS[[name]])

        plot(fitted(MODELS[[name]]), e, pch = 20, col = BLUE,
             ylim = range(e, K2 * c(-1, 1) * sd(e)),
             xlab = "Цена от модела (евро)", ylab = "Остатък (евро)",
             main = paste(name, "- остатъци"))
        abline(h = 0, col = "forestgreen", lwd = 2)
        abline(h = K1 * c(-1, 1) * sd(e), col = "red",    lwd = 2, lty = 4)
        abline(h = K2 * c(-1, 1) * sd(e), col = "purple", lwd = 2, lty = 4)

        qqnorm(e, pch = 20, col = BLUE,
               xlab = "Теоретични квантили", ylab = "Квантили на остатъците",
               main = paste(name, "- квантили"))
        qqline(e, col = "red", lwd = 2)
    }
})



################################################################
#       7. Извод и заключение
################################################################

LEVELS  = c("low", "middle", "high")
BREAKS  = c(-Inf, 200000, 400000, Inf)
flows   <- table(Real      = cut(dataDF$prices, BREAKS,
                                 labels = LEVELS, right = FALSE),
                 Predicted = cut(dataDF$predicted, BREAKS,
                                 labels = LEVELS, right = FALSE))

print(flows)
SAVE_TABLE(as.data.frame(flows), "Results_019")
