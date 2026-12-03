data <- read.csv(file.choose())

dim(data)
names(data)
head(data)
colSums(is.na(data))

data$exposed <- ifelse(data$educ <= 2, 1, 0)

table(data$exposed)


tapply(data$age, data$exposed, mean)
tapply(data$age, data$exposed, sd)

vars <- c("age_cat", "female", "married",
          "dm", "htn", "phys_activity")

for (v in vars) {
  cat("\n", v, "\n")
  
  tab <- table(data[[v]], data$exposed)
  
  print(tab)
  print(round(prop.table(tab, margin = 2) * 100, 1))
}

table(data$dead, data$exposed)

CIR <- (787 / 2368) / (306 / 1344)

SE <- sqrt(1 / 787 - 1 / 2368 +
             1 / 306 - 1 / 1344)

CI <- exp(log(CIR) + c(-1, 1) * 1.96 * SE)

CIR
CI

tab <- table(data$dead, data$exposed)

result <- chisq.test(tab, correct = FALSE)

result

pchisq(45.21398189, df = 1,lower.tail = FALSE)
