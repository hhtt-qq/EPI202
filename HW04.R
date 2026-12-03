data <- read.csv(file.choose())

dim(data)
names(data)
head(data)
colSums(is.na(data))

# Question 1
data$exposed <- ifelse(data$educ <= 2, 1, 0)

table(data$exposed)

tab0 <- with(subset(data, married == 0),
             table(dead, exposed))

tab1 <- with(subset(data, married == 1),
             table(dead, exposed))

tab0
tab1

calc_or <- function(a, b, c, d) {
  OR <- a * d / (b * c)
  SE <- sqrt(1/a + 1/b + 1/c + 1/d)
  
  lower <- exp(log(OR) - 1.96 * SE)
  upper <- exp(log(OR) + 1.96 * SE)
  
  round(c(OR = OR, Lower = lower,
          Upper = upper), 3)
}

calc_or(353, 111, 546, 273)
calc_or(434, 195, 1035, 765)

# Question 2
a <- c(353, 434)
b <- c(111, 195)
c <- c(546, 1035)
d <- c(273, 765)

T <- a + b + c + d

OR_MH <- sum(a*d/T) / sum(b*c/T)

OR_MH

tab <- with(data, table(dead, exposed, married))

mh <- mantelhaen.test(tab, correct = FALSE)

mh$estimate
mh$conf.int

# Question 3

data$low_educ <- data$exposed
data$marital <- data$married

model3 <- glm(
  dead ~ low_educ + marital,
  data = data,
  family = binomial(link = "logit")
)

summary(model3)
coef(model3)

exp(coef(model3)["low_educ"])

predict(
  model3,
  newdata = data.frame(
    low_educ = 1,
    marital = 0
  ),
  type = "response"
)

predict(
  model3,
  newdata = data.frame(
    low_educ = 1,
    marital = 1
  ),
  type = "response"
)

# Question 4

model4 <- glm(
  dead ~ low_educ * marital,
  data = data,
  family = binomial(link = "logit")
)

summary(model4)
coef(model4)

beta0 <- coef(model4)[1]
beta1 <- coef(model4)[2]
beta2 <- coef(model4)[3]
beta3 <- coef(model4)[4]

exp(beta1)
exp(beta1 + beta3)

predict(
  model4,
  newdata = data.frame(
    low_educ = 1,
    marital = 0
  ),
  type = "response"
)

predict(
  model4,
  newdata = data.frame(
    low_educ = 1,
    marital = 1
  ),
  type = "response"
)

# Question 5(a)

model_unadj <- glm(
  dead ~ low_educ,
  data = data,
  family = binomial(link = "logit")
)

summary(model_unadj)

model_partial <- glm(
  dead ~ low_educ + marital + age + female,
  data = data,
  family = binomial(link = "logit")
)

summary(model_partial)

model_full <- glm(
  dead ~ low_educ + marital + age + female + dm + htn,
  data = data,
  family = binomial(link = "logit")
)

summary(model_full)

get_or <- function(model, variable) {
  
  beta <- coef(summary(model))[variable, "Estimate"]
  se <- coef(summary(model))[variable, "Std. Error"]
  
  OR <- exp(beta)
  lower <- exp(beta - 1.96 * se)
  upper <- exp(beta + 1.96 * se)
  
  c(Beta = beta, SE = se,
    OR = OR, Lower = lower, Upper = upper)
}

results <- rbind(
  Unadjusted = get_or(model_unadj, "low_educ"),
  Partially_adjusted = get_or(model_partial, "low_educ"),
  Fully_adjusted = get_or(model_full, "low_educ")
)

round(results, 6)

# Question 5(b)

beta_age <- coef(summary(model_full))["age", "Estimate"]
se_age <- coef(summary(model_full))["age", "Std. Error"]

beta_age
se_age

OR_age5 <- exp(5 * beta_age)

lower_age5 <- exp(5 * beta_age - 1.96 * 5 * se_age)
upper_age5 <- exp(5 * beta_age + 1.96 * 5 * se_age)

round(c(OR = OR_age5,
        Lower = lower_age5,
        Upper = upper_age5), 6)

# Question 5(c)

model_inter <- glm(
  dead ~ low_educ * dm + marital + age + female + htn,
  data = data,
  family = binomial(link = "logit")
)

summary(model_inter)

get_or(model_inter, "low_educ")

b <- coef(model_inter)
V <- vcov(model_inter)

beta_dm1 <- b["low_educ"] + b["low_educ:dm"]

se_dm1 <- sqrt(
  V["low_educ", "low_educ"] +
    V["low_educ:dm", "low_educ:dm"] +
    2 * V["low_educ", "low_educ:dm"]
)

OR_dm1 <- exp(beta_dm1)
lower_dm1 <- exp(beta_dm1 - 1.96 * se_dm1)
upper_dm1 <- exp(beta_dm1 + 1.96 * se_dm1)

round(c(
  Beta = unname(beta_dm1),
  SE = se_dm1,
  OR = unname(OR_dm1),
  Lower = unname(lower_dm1),
  Upper = unname(upper_dm1)
), 6)

interaction_result <- coef(summary(model_inter))[
  "low_educ:dm", ]

interaction_result

# Question 5(d)

b1 <- coef(model_inter)["low_educ"]
b2 <- coef(model_inter)["dm"]
b3 <- coef(model_inter)["low_educ:dm"]

b1
b2
b3

OR10 <- exp(b1)
OR01 <- exp(b2)
OR11 <- exp(b1 + b2 + b3)

RERI_OR <- OR11 - OR10 - OR01 + 1

OR10
OR01
OR11
RERI_OR


get_risk <- function(educ, diabetes) {
  newdata <- data
  
  newdata$low_educ <- educ
  newdata$dm <- diabetes
  
  mean(predict(model_inter,
               newdata = newdata,
               type = "response"))
}

p00 <- get_risk(0, 0)
p10 <- get_risk(1, 0)
p01 <- get_risk(0, 1)
p11 <- get_risk(1, 1)

CIR10 <- p10 / p00
CIR01 <- p01 / p00
CIR11 <- p11 / p00

RERI <- CIR11 - CIR10 - CIR01 + 1

c(p00, p10, p01, p11)
c(CIR10, CIR01, CIR11)
RERI

get_gradient <- function(educ, diabetes) {
  nd <- data
  nd$low_educ <- educ
  nd$dm <- diabetes
  
  X <- model.matrix(
    delete.response(terms(model_inter)), nd
  )
  
  p <- predict(model_inter,
               newdata = nd,
               type = "response")
  
  colMeans(X * as.numeric(p * (1 - p)))
}

g00 <- get_gradient(0, 0)
g10 <- get_gradient(1, 0)
g01 <- get_gradient(0, 1)
g11 <- get_gradient(1, 1)

g <- (g11 - g10 - g01 + g00) / p00 -
  RERI * g00 / p00

SE_RERI <- sqrt(
  drop(t(g) %*% vcov(model_inter) %*% g)
)

c(
  RERI = RERI,
  SE = SE_RERI,
  Lower = RERI - 1.96 * SE_RERI,
  Upper = RERI + 1.96 * SE_RERI
)

# Question 5(e)

model_extra <- glm(
  dead ~ low_educ + marital,
  data = data,
  family = binomial(link = "logit")
)

summary(model_extra)

exp(coef(model_extra)["low_educ"])
