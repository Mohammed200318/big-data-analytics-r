# Set your working directory to the folder that contains the data files:
# setwd("path/to/big-data-analytics-r/data")
options(digits=3)
ls()
load(file="labs.data")
ls()

rm(lab2)
ds <- lab1
colnames(ds) <- c("income", "rooms")

summary(ds$income)
range(ds$income)
sd(ds$income)
var(ds$income)

plot(density(ds$income))

summary(ds$rooms)
range(ds$rooms)
sd(ds$rooms)
plot(as.factor(ds$rooms))

m <- mean(ds$income, trim=0.10)

ds <- subset(ds, income >= 10000 & income < 1000000)
summary(ds)
quantile(ds$income, seq(from=0, to=1, length=11))

breaks <- c(0, 23000, 52000, 82000, 250000, 999999)
labels <- c("Poverty", "LowerMid", "UpperMid", "Wealthy", "Rich")

wealth <- cut(ds$income, breaks=breaks, labels=labels)

ds <- cbind(ds, wealth)
head(ds)

wt <- table(wealth)
percent <- wt / sum(wt) * 100
wt <- rbind(wt, percent)
wt
plot(wt)

nt <- table(wealth, ds$rooms)
print(nt)
plot(nt)

rm(wealth, breaks, labels)
save(ds, wt, nt, file="Census.Rdata")

library(MASS)

with(ds, {
  hist(income, main="Distribution of Household Income", freq=FALSE)
  lines(density(income), lty=2, lwd=2)
  xvals <- seq(from=min(income), to=max(income), length=100)
  param <- fitdistr(income, "lognormal")
  lines(xvals, dlnorm(xvals,
                      meanlog=param$estimate[1],
                      sdlog=param$estimate[2]),
        col="blue")
})

logincome <- log10(ds$income)

hist(logincome,
     main="Distribution of Household Income",
     freq=FALSE)

lines(density(logincome), lty=2, lwd=2)

xvals <- seq(from=min(logincome),
             to=max(logincome),
             length=100)

param <- fitdistr(logincome, "normal")

lines(xvals,
      dnorm(xvals, param$estimate[1], param$estimate[2]),
      lwd=2,
      col="blue")

with(ds, cor(income, rooms))
with(ds, cor(log(income), rooms))

n <- length(ds$income)
with(ds, cor(runif(n), rooms))

boxplot(income ~ as.factor(rooms),
        data=ds,
        range=0,
        outline=FALSE,
        log="y",
        xlab="# rooms",
        ylab="Income")

boxplot(rooms ~ wealth,
        data=ds,
        main="Room by Wealth",
        xlab="Category",
        ylab="# rooms")

offers <- sample(c("noffer", "offer1", "offer2"),
                 size=500,
                 replace=TRUE)

head(offers)

purchasesize <- ifelse(
  offers=="noffer",
  rlnorm(500, meanlog=log(25)),
  ifelse(
    offers=="offer1",
    rlnorm(500, meanlog=log(50)),
    rlnorm(500, meanlog=log(55))
  )
)

head(purchasesize)

offertest <- data.frame(
  offer=offers,
  purchase_amt=purchasesize
)

summary(offertest)

aggregate(
  x=offertest$purchase_amt,
  by=list(offertest$offer),
  FUN=mean
)

boxplot(purchase_amt ~ as.factor(offer),
        data=offertest,
        log="y")

model <- lm(
  log10(purchase_amt) ~ as.factor(offer),
  data=offertest
)

summary(model)

TukeyHSD(aov(model))

library(lattice)

densityplot(
  ~ purchase_amt,
  group=offer,
  data=offertest,
  auto.key=TRUE
)

densityplot(
  ~ log10(purchase_amt),
  group=offer,
  data=offertest,
  auto.key=TRUE
)

densityplot(
  ~ purchase_amt | offer,
  data=offertest
)

densityplot(
  ~ log10(purchase_amt) | offer,
  data=offertest
)

library(ggplot2)

ggplot(
  data=offertest,
  aes(x=as.factor(offer), y=purchase_amt)
) +
  geom_point(position="jitter", alpha=0.2) +
  geom_boxplot(alpha=0.1, outlier.size=0) +
  scale_y_log10()

ggplot(data=offertest) +
  geom_density(
    aes(x=purchase_amt, colour=as.factor(offer))
  )

ggplot(data=offertest) +
  geom_density(
    aes(x=purchase_amt, colour=as.factor(offer))
  ) +
  scale_x_log10()

x <- rnorm(10)
y <- rnorm(10, 2)

pooled.var <- function(x, y) {
  nx <- length(x)
  ny <- length(y)
  stdx <- sd(x)
  stdy <- sd(y)
  num <- (nx-1)*stdx^2 + (ny-1)*stdy^2
  denom <- nx + ny - 2
  (num/denom) * (1/nx + 1/ny)
}

mx <- mean(x)
my <- mean(y)

mx - my

pooled.var(x, y)

tstat <- (mean(x) - mean(y)) / sqrt(pooled.var(x, y))
tstat

dof <- length(x) + length(y) - 2
dof

tailarea <- pt(tstat, dof)
pvalue <- 2 * min(tailarea, 1-tailarea)
pvalue

t.test(x, y, var.equal=TRUE)