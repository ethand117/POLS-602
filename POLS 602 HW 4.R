##Clear your environment
rm(list = ls())

#Packages
library(ggplot2)
set.seed(117)

#Data
dta <- read.csv("thermometers_hw04.csv")
dta <- dta[!is.na(dta$ft_immig) & !is.na(dta$ft_dem), ]

#a.
dta$ord <- pmin(floor(dta$ft_immig / 20) + 1, 5)
fit_a <- lm(ord ~ ft_dem, data = dta)
print(summary(fit_a))

#b.
slopes_b <- numeric(4)
for (k in 2:5) {
  dta$bin <- as.numeric(dta$ord >= k)
  slopes_b[k - 1] <- coef(lm(bin ~ ft_dem, data = dta))["ft_dem"]
}
slopes_b
sum(slopes_b)
coef(fit_a)["ft_dem"]

#c.
dta$bin3 <- as.numeric(dta$ord >= 3)
fit_c <- lm(bin3 ~ ft_dem, data = dta)

res_a <- ggplot(data.frame(fit = fitted(fit_a), res = resid(fit_a)), aes(x = fit, y = res)) +
  geom_point(alpha = 0.3) +
  geom_hline(yintercept = 0, colour = "red4") +
  labs(title = "Residuals vs Fitted: Ordinal Model", x = "Fitted values", y = "Residuals") +
  theme_bw()
res_a

res_c <- ggplot(data.frame(fit = fitted(fit_c), res = resid(fit_c)), aes(x = fit, y = res)) +
  geom_point(alpha = 0.3) +
  geom_hline(yintercept = 0, colour = "red4") +
  labs(title = "Residuals vs Fitted: Binary Model (k = 3)", x = "Fitted values", y = "Residuals") +
  theme_bw()
res_c

#d.
Ks <- c(3, 5, 10, 50, 100)
out <- data.frame(K = Ks, slope_pts = NA, r2 = NA)
for (i in 1:5) {
  K <- Ks[i]
  dta$cat_k <- pmin(floor(dta$ft_immig * K / 100) + 1, K)
  f <- lm(cat_k ~ ft_dem, data = dta)
  out$slope_pts[i] <- coef(f)["ft_dem"] * 100 / K
  out$r2[i] <- summary(f)$r.squared
}
out

raw <- lm(ft_immig ~ ft_dem, data = dta)
coef(raw)["ft_dem"]
summary(raw)$r.squared
