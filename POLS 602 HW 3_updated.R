#Clear your environment
rm(list = ls())

#Packages
set.seed(117)

#2a.
dta <- read.csv("thermometers_hw03.csv")
dta <- dta[!is.na(dta$ft_police) & !is.na(dta$ft_muslim), ]
dta$party_id <- relevel(factor(dta$party_id), ref = "Democrat")

#2b.
fit_b <- lm(ft_police ~ party_id, data = dta)
print(summary(fit_b))
#Intercept = Democrat mean; each coefficient = party mean - Democrat mean
coef(fit_b)["(Intercept)"]                                 #Democrat mean
coef(fit_b)["(Intercept)"] + coef(fit_b)[-1]               #other party means
tapply(dta$ft_police, dta$party_id, mean)                  #check against sample means

#2c.
pooled <- lm(ft_police ~ ft_muslim, data = dta)
fe_party <- lm(ft_police ~ ft_muslim + party_id, data = dta)
print(summary(pooled))
print(summary(fe_party))
coef(pooled)["ft_muslim"]
coef(fe_party)["ft_muslim"]

#2d.
dta$police_dm <- dta$ft_police - ave(dta$ft_police, dta$party_id)
dta$muslim_dm <- dta$ft_muslim - ave(dta$ft_muslim, dta$party_id)
demeaned <- lm(police_dm ~ muslim_dm, data = dta)
print(summary(demeaned))
coef(demeaned)["muslim_dm"]
coef(fe_party)["ft_muslim"]

within_share <- var(dta$muslim_dm) / var(dta$ft_muslim)
within_share                                               #within-party share of total variance
1 - within_share                                           #between-party share

#2e.
fe_neigh <- lm(ft_police ~ ft_muslim + factor(neighborhood), data = dta)
summary(pooled)$coefficients["ft_muslim", 1:2]
summary(fe_party)$coefficients["ft_muslim", 1:2]
summary(fe_neigh)$coefficients["ft_muslim", 1:2]

#2f.
fe_ctrl <- lm(ft_police ~ ft_muslim + party_id + factor(educ) + factor(race) + factor(sex), data = dta)
print(summary(fe_ctrl))
coef(fe_party)["ft_muslim"]
coef(fe_ctrl)["ft_muslim"]

#2g.
inter <- lm(ft_police ~ ft_muslim * party_id, data = dta)
print(summary(inter))
#Slope for each party: base slope (Democrat) + interaction term
b <- coef(inter)
b["ft_muslim"]
b["ft_muslim"] + b[grep("^ft_muslim:party_id", names(b))]

#F-test of equal slopes
anova(fe_party, inter)

#R-squared and RMSE
models <- list(Pooled = pooled, PartyFE = fe_party, Interaction = inter)
data.frame(
  r2   = sapply(models, function(m) summary(m)$r.squared),
  rmse = sapply(models, function(m) sqrt(mean(resid(m)^2)))
)

