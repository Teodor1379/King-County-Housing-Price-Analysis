################################################################
#       1. Цел на изследването: настройки, данни, променливи
################################################################

PACKAGES = c("nortest", "lmtest", "DescTools", "ggplot2", "gplots", "corrplot")

for (package in PACKAGES) {
    suppressPackageStartupMessages(library(package, character.only = TRUE))
}

DATA_FILE   = "Data/Data_000.csv"
FIGURES     = "Figures"
RESULTS     = c(csv = "Results/Results_001", json = "Results/Results_002")

ALPHA       = 0.05
DPI         = 150
WIDTH       = 10
BLUE        = rgb(0.27, 0.51, 0.71, 0.3)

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

SEED = 2024

set.seed(SEED)

homes <- read.csv(DATA_FILE)

cleaning <- list(rows       = nrow(homes),
                 columns    = ncol(homes),
                 missing    = sum(is.na(homes)),
                 duplicated = sum(duplicated(homes)),
                 resold     = sum(duplicated(homes$id)))

print(unlist(cleaning))
SAVE_VALUES(cleaning, "Results_001")

homes$price     <- homes$price / 1000
homes$living    <- homes$sqft_living
homes$living15  <- homes$sqft_living15
homes$lot       <- homes$sqft_lot
homes$condition <- factor(homes$condition)
homes$basement  <- factor(homes$sqft_basement > 0,
                          levels = c(FALSE, TRUE), labels = c("No", "Yes"))

TARGET      = "price"
NUMERIC     = c("living", "living15", "lot")
CONTINUOUS  = c(TARGET, NUMERIC)
CATEGORICAL = "condition"



################################################################
#       2. Едномерен анализ
################################################################

center <- t(sapply(homes[CONTINUOUS], function(x) {
    c(Mean   = mean(x),     Median = median(x),
      Mode   = Mode(x)[1],  Min    = min(x),
      Q1     = unname(quantile(x, 0.25)),
      Q3     = unname(quantile(x, 0.75)),
      Max    = max(x))
}))

variation <- t(sapply(homes[CONTINUOUS], function(x) {
    c(Range  = max(x) - min(x),     Var = var(x),
      SD     = sd(x),               IQR = IQR(x),
      MAD    = mad(x))
}))

print(round(center, 3)); print(round(variation, 3))

SAVE_TABLE(center,    "Results_001")
SAVE_TABLE(variation, "Results_002")

SAVE_PLOT("Images_001", 7.6, c(3, 4), {
    for (v in CONTINUOUS) {
        x <- homes[[v]]

        plot(density(x), lwd = 2, col = "blue", main = v,
             xlab = "", ylab = "Плътност")
        abline(v = mean(x) + c(-3, 0, 3) * sd(x), lwd = 2,
               col = c("black", "red", "black"))
    }

    for (v in CONTINUOUS) {
        hist(homes[[v]], breaks = 30, col = "steelblue", border = "white",
             main = "", xlab = "", ylab = "Честота")
    }

    for (v in CONTINUOUS) {
        boxplot(homes[[v]], horizontal = TRUE, col = "palevioletred",
                xlab = v)
    }
})

normality <- t(sapply(homes[CONTINUOUS], function(x) {
    test <- ad.test(x)

    c(AD = unname(test$statistic), p.value = test$p.value)
}))

print(normality)
SAVE_TABLE(normality, "Results_003")

categories <- data.frame(Count = as.vector(table(homes$condition)),
                         Share = as.vector(prop.table(table(homes$condition))),
                         row.names = levels(homes$condition))

print(categories)
SAVE_TABLE(categories, "Results_004")

SAVE_PLOT("Images_002", 2.8, c(1, 1), {
    barplot(prop.table(table(homes$condition)), horiz = TRUE, las = 1,
            col = "steelblue", border = "white", xlim = c(0, 0.7),
            xlab = "Дял от жилищата", ylab = "condition")
})

GROUPS <- function(f) {
    result <- sapply(homes[CONTINUOUS], function(x) tapply(x, homes$condition, f))
    data.frame(Count = as.vector(table(homes$condition)), result)
}

groups.mean   <- GROUPS(mean)
groups.median <- GROUPS(median)
groups.sd     <- GROUPS(sd)
groups.mad    <- GROUPS(mad)

print(groups.mean); print(groups.median); print(groups.sd); print(groups.mad)

SAVE_TABLE(groups.mean,   "Results_005")
SAVE_TABLE(groups.median, "Results_006")
SAVE_TABLE(groups.sd,     "Results_007")
SAVE_TABLE(groups.mad,    "Results_008")



################################################################
#       3. Многомерен анализ
################################################################

SAVE_PLOT("Images_003", 3.8, c(1, 2), {
    boxplot(price ~ condition, data = homes, xlab = "condition",
            ylab = "price (хил. долара)", col = "lightblue", main = "Boxplot")
    suppressWarnings(
        plotmeans(price ~ condition, data = homes, xlab = "condition",
                  ylab = "price (хил. долара)", n.label = FALSE,
                  barcol = "red", gap = 0,
                  main = "Средни с доверителни интервали"))
})

violin <- ggplot(homes, aes(x = condition, y = price, fill = condition)) +
    geom_violin(trim = FALSE) + coord_flip() + scale_y_log10() +
    stat_summary(fun = mean, geom = "point", color = "black") +
    labs(x = "condition", y = "price (хил. долара, логаритмична скала)") +
    theme_grey(base_size = 10) + theme(legend.position = "none")

ggsave(file.path(FIGURES, "Images_004.png"), violin,
       width = WIDTH, height = 3.6, dpi = DPI)

correlations <- t(sapply(NUMERIC, function(v) {
    c(Pearson  = cor(homes[[v]], homes$price, method = "pearson"),
      Spearman = cor(homes[[v]], homes$price, method = "spearman"),
      Kendall  = cor(homes[[v]], homes$price, method = "kendall"))
}))

print(round(correlations, 4))
SAVE_TABLE(correlations, "Results_009")

SAVE_PLOT("Images_005", 3.8, c(1, 3), {
    for (v in NUMERIC) {
        plot(homes[[v]], homes$price, pch = 20, cex = 0.4, col = BLUE,
             xlab = v, ylab = "price (хил. долара)", main = paste("price ~", v))
        abline(lm(homes$price ~ homes[[v]]), col = "forestgreen",
               lwd = 2, lty = 4)
        legend("topright", bty = "n", cex = 0.85, legend = c(
            paste("Pearson:",  round(correlations[v, "Pearson"],  2)),
            paste("Spearman:", round(correlations[v, "Spearman"], 2)),
            paste("Kendall:",  round(correlations[v, "Kendall"],  2))))
    }
})

cor.matrix <- cor(homes[CONTINUOUS])

print(round(cor.matrix, 3))
SAVE_TABLE(cor.matrix, "Results_010")

SAVE_PLOT("Images_006", 4.2, c(1, 1), {
    corrplot(corr = cor.matrix, method = "circle", addCoef.col = "black",
             tl.col = "black", mar = c(0, 0, 0, 0))
})



################################################################
#       4. Проверка на хипотези
################################################################

MU = 500

checks <- c(sapply(split(homes$price, homes$basement),
                   function(x) ad.test(x)$p.value),
            sapply(split(homes$price, homes$condition),
                   function(x) ad.test(x)$p.value))

print(checks)
SAVE_TABLE(data.frame(Count   = c(table(homes$basement), table(homes$condition)),
                      p.value = checks), "Results_011")

H1 <- wilcox.test(x = homes$price, alternative = "two.sided", mu = MU)
H2 <- wilcox.test(price ~ basement, data = homes, alternative = "two.sided")
H3 <- kruskal.test(price ~ condition, data = homes)

print(H1); print(H2); print(H3)

N  = sum(homes$price != MU)
N1 = sum(homes$basement == "No")
N2 = sum(homes$basement == "Yes")

Z1 = sign(H1$statistic - N * (N + 1) / 4) * qnorm(H1$p.value / 2, lower.tail = FALSE)
Z2 = sign(H2$statistic - N1 * N2 / 2) * qnorm(H2$p.value / 2, lower.tail = FALSE)

hypotheses <- data.frame(
    Test      = c("Wilcoxon", "Wilcoxon", "Kruskal-Wallis"),
    Statistic = c(H1$statistic, H2$statistic, H3$statistic),
    p.value   = c(H1$p.value, H2$p.value, H3$p.value),
    row.names = c("H1", "H2", "H3"))

print(hypotheses)
SAVE_TABLE(hypotheses, "Results_012")

basement.groups <- data.frame(
    Count  = as.vector(table(homes$basement)),
    Mean   = as.vector(tapply(homes$price, homes$basement, mean)),
    Median = as.vector(tapply(homes$price, homes$basement, median)),
    Living = as.vector(tapply(homes$living, homes$basement, median)),
    row.names = levels(homes$basement))

print(basement.groups)
SAVE_TABLE(basement.groups, "Results_013")

SAVE_VALUES(list(mu        = MU,
                 mean      = mean(homes$price),
                 median    = median(homes$price),
                 below     = mean(homes$price < MU),
                 z1        = unname(Z1),
                 z2        = unname(Z2),
                 z.crit    = qnorm(1 - ALPHA / 2),
                 chi.df    = unname(H3$parameter),
                 chi.value = unname(H3$statistic),
                 chi.crit  = qchisq(1 - ALPHA, H3$parameter)), "Results_002")

pairs <- pairwise.wilcox.test(homes$price, homes$condition,
                              p.adjust.method = "holm")

print(pairs)
SAVE_TABLE(pairs$p.value, "Results_014")

SAVE_VALUES(list(count    = sum(!is.na(pairs$p.value)),
                 rejected = sum(pairs$p.value < ALPHA, na.rm = TRUE)), "Results_003")



################################################################
#       5. Линейни модели и избор на най-добрия
################################################################

M1 <- lm(price ~ living,   data = homes)
M2 <- lm(price ~ living15, data = homes)
M3 <- lm(price ~ lot,      data = homes)

MODELS <- list(M1 = M1, M2 = M2, M3 = M3)

for (name in names(MODELS)) {
    print(name)
    print(summary(MODELS[[name]]))
}

estimates <- data.frame(
    Variable  = sapply(MODELS, function(m) names(coef(m))[2]),
    Intercept = sapply(MODELS, function(m) coef(m)[[1]]),
    Slope     = sapply(MODELS, function(m) coef(m)[[2]]),
    Std.Error = sapply(MODELS, function(m) summary(m)$coefficients[2, 2]),
    t         = sapply(MODELS, function(m) summary(m)$coefficients[2, 3]),
    p.value   = sapply(MODELS, function(m) summary(m)$coefficients[2, 4]),
    Lower     = sapply(MODELS, function(m) confint(m, level = 1 - ALPHA)[2, 1]),
    Upper     = sapply(MODELS, function(m) confint(m, level = 1 - ALPHA)[2, 2]),
    SD        = sapply(NUMERIC, function(v) sd(homes[[v]])))

print(estimates)
SAVE_TABLE(estimates, "Results_015")

comparison <- data.frame(
    Variable  = estimates$Variable,
    R2        = sapply(MODELS, function(m) summary(m)$r.squared),
    R2.adj    = sapply(MODELS, function(m) summary(m)$adj.r.squared),
    Sigma     = sapply(MODELS, function(m) summary(m)$sigma),
    MAE       = sapply(MODELS, function(m) mean(abs(residuals(m)))),
    p.value   = estimates$p.value)

SIGNIFICANT         <- comparison$p.value < ALPHA
BEST_NAME           <- names(MODELS)[SIGNIFICANT][which.max(comparison$R2.adj[SIGNIFICANT])]
BEST                <- MODELS[[BEST_NAME]]
comparison$Selected <- names(MODELS) == BEST_NAME

print(comparison)
SAVE_TABLE(comparison, "Results_016")

homes$predicted <- fitted(BEST)
homes$error     <- residuals(BEST)

ERRORS <- function(group) {
    data.frame(Count = as.vector(table(group)),
               Price = as.vector(tapply(homes$price, group, mean)),
               Bias  = as.vector(tapply(homes$error, group, mean)),
               MAE   = as.vector(tapply(abs(homes$error), group, mean)),
               row.names = levels(group))
}

homes$living.group <- cut(homes$living, right = FALSE,
                          breaks = c(0, 1000, 2000, 3000, 4000, Inf),
                          labels = c("under 1000", "1000-2000", "2000-3000",
                                     "3000-4000", "over 4000"))

errors.living    <- ERRORS(homes$living.group)
errors.condition <- ERRORS(homes$condition)
errors.water     <- ERRORS(factor(homes$waterfront, labels = c("No", "Yes")))

print(errors.living); print(errors.condition); print(errors.water)

SAVE_TABLE(errors.living,    "Results_017")
SAVE_TABLE(errors.condition, "Results_018")
SAVE_TABLE(errors.water,     "Results_019")

SHOWN   = c("living", "living15", "lot", "condition", "waterfront",
            "price", "predicted")
largest <- homes[order(-abs(homes$error))[1:8], c(SHOWN, "error")]

print(largest)
SAVE_TABLE(largest, "Results_020")

SAVE_PLOT("Images_007", 3.8, c(1, 2), {
    plot(homes$predicted, homes$price, pch = 20, cex = 0.4, col = BLUE,
         xlab = "Модел (хил. долара)", ylab = "Реална цена (хил. долара)",
         main = "Реална цена и стойност от модела")
    abline(a = 0, b = 1, col = "red", lwd = 2)

    hist(homes$error, breaks = 60, col = "steelblue", border = "white",
         xlab = "Грешка (хил. долара)", ylab = "Честота",
         main = "Разпределение на грешките")
})

SAVE_VALUES(list(best   = BEST_NAME,
                 rmse   = sqrt(mean(homes$error^2)),
                 mae    = mean(abs(homes$error)),
                 within = mean(abs(homes$error) <= 100)), "Results_004")

BASE       <- lm(price ~ 1, data = homes)
base.error <- residuals(BASE)

ACCURACY <- function(error) {
    c(Median = median(error),
      MAE    = mean(abs(error)),
      RMSE   = sqrt(mean(error^2)),
      Within = mean(abs(error) <= 100))
}

accuracy <- rbind(base = ACCURACY(base.error), best = ACCURACY(homes$error))

print(accuracy)
SAVE_TABLE(accuracy, "Results_021")

SAVE_VALUES(list(gain = 1 - accuracy["best", "MAE"] / accuracy["base", "MAE"]),
            "Results_005")

LIVING_VALUES = c(1000, 2000, 3000, 4000)

new        <- data.frame(living = LIVING_VALUES)
confidence <- predict(BEST, new, interval = "confidence", level = 1 - ALPHA)
prediction <- predict(BEST, new, interval = "prediction", level = 1 - ALPHA)

predictions <- data.frame(Fit        = confidence[, "fit"],
                          Conf.Lower = confidence[, "lwr"],
                          Conf.Upper = confidence[, "upr"],
                          Pred.Lower = prediction[, "lwr"],
                          Pred.Upper = prediction[, "upr"],
                          row.names  = LIVING_VALUES)

print(predictions)
SAVE_TABLE(predictions, "Results_022")

own <- predict(BEST, homes, interval = "prediction", level = 1 - ALPHA)

SAVE_VALUES(list(coverage = mean(homes$price >= own[, "lwr"] &
                                 homes$price <= own[, "upr"])), "Results_006")

index  <- sample(nrow(homes), nrow(homes) %/% 2)
first  <- homes[index, ]
second <- homes[-index, ]

HALF         <- lm(formula(BEST), data = first)
first.error  <- residuals(HALF)
second.error <- second$price - predict(HALF, second)

R2 <- function(error, real) {
    1 - sum(error^2) / sum((real - mean(real))^2)
}

halves <- data.frame(
    Count     = c(nrow(homes), nrow(first), nrow(second)),
    Intercept = c(coef(BEST)[[1]], coef(HALF)[[1]], NA),
    Slope     = c(coef(BEST)[[2]], coef(HALF)[[2]], NA),
    MAE       = c(mean(abs(homes$error)), mean(abs(first.error)),
                  mean(abs(second.error))),
    RMSE      = c(sqrt(mean(homes$error^2)), sqrt(mean(first.error^2)),
                  sqrt(mean(second.error^2))),
    R2        = c(R2(homes$error, homes$price), R2(first.error, first$price),
                  R2(second.error, second$price)),
    row.names = c("all", "first", "second"))

print(halves)
SAVE_TABLE(halves, "Results_023")



################################################################
#       6. Диагностика на моделите
################################################################

diagnostics <- t(sapply(MODELS, function(m) {
    ad <- ad.test(residuals(m))
    bp <- bptest(m)
    dw <- dwtest(m)

    c(AD   = unname(ad$statistic), AD.p = ad$p.value,
      BP   = unname(bp$statistic), BP.p = unname(bp$p.value),
      DW   = unname(dw$statistic), DW.p = dw$p.value)
}))

print(round(diagnostics, 4))
SAVE_TABLE(diagnostics, "Results_024")

shuffled <- homes[sample(nrow(homes)), ]

order.check <- t(sapply(MODELS, function(m) {
    file   <- dwtest(m)
    random <- dwtest(formula(m), data = shuffled)

    c(DW.file   = unname(file$statistic),   p.file   = file$p.value,
      DW.random = unname(random$statistic), p.random = random$p.value)
}))

print(round(order.check, 4))
SAVE_TABLE(order.check, "Results_025")

K = qnorm(1 - ALPHA / 2)

SAVE_PLOT("Images_008", 9, c(3, 3), {
    for (name in names(MODELS)) {
        m <- MODELS[[name]]

        plot(fitted(m), residuals(m), pch = 20, cex = 0.4, col = BLUE,
             xlab = "Прогноза", ylab = "Остатък",
             main = paste(name, "- остатъци"))
        abline(h = 0, col = "forestgreen", lwd = 2)
        abline(h = K * c(-1, 1) * sd(residuals(m)),
               col = "red", lwd = 2, lty = 4)

        hist(residuals(m), breaks = 60, col = "steelblue", border = "white",
             xlab = "Остатък", ylab = "Честота",
             main = paste(name, "- хистограма"))

        qqnorm(residuals(m), pch = 20, cex = 0.4, col = BLUE,
               xlab = "Теоретични квантили", ylab = "Квантили на остатъците",
               main = paste(name, "- квантили"))
        qqline(residuals(m), col = "red", lwd = 2)
    }
})

DECILES      <- quantile(homes$living, seq(0, 1, 0.1))
homes$decile <- cut(homes$living, breaks = DECILES, include.lowest = TRUE)

linearity <- data.frame(Living = as.vector(tapply(homes$living, homes$decile, mean)),
                        Price  = as.vector(tapply(homes$price, homes$decile, mean)),
                        Bias   = as.vector(tapply(homes$error, homes$decile, mean)),
                        SD     = as.vector(tapply(homes$error, homes$decile, sd)),
                        row.names = 1:10)

print(linearity)
SAVE_TABLE(linearity, "Results_026")

SAVE_PLOT("Images_009", 3.8, c(1, 2), {
    plot(linearity$Living, linearity$Price, pch = 20, cex = 1.6, col = "steelblue",
         xlab = "living", ylab = "Средна цена (хил. долара)",
         main = "Средна цена по десетини на living")
    abline(BEST, col = "red", lwd = 2)

    barplot(linearity$SD, names.arg = rownames(linearity),
            col = "steelblue", border = "white",
            xlab = "Десетина на living", ylab = "Ст. откл. на грешката",
            main = "Разсейване на грешките по десетини")
})



################################################################
#       7. Извод и заключение
################################################################

LEVELS  = c("low", "middle", "high")
BREAKS  = c(-Inf, 350, 600, Inf)
flows   <- table(Real      = cut(homes$price, BREAKS,
                                 labels = LEVELS, right = FALSE),
                 Predicted = cut(homes$predicted, BREAKS,
                                 labels = LEVELS, right = FALSE))

print(flows)
SAVE_TABLE(as.data.frame(flows), "Results_027")
