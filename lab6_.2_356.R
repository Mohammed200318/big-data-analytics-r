x <-c(1,2,3,4,5,6,7,8)
y <-c(2,5,5,9,10,14,13,15)

plot(x,y)

x <-c(1,2,3,4,5,6,7,8)
y <-c(2,5,5,9,10,14,13,15)

plot(x,y)

x_line <-c(1,2,3,4,5,6,7,8)
y_line <-c(2,4,6,8,10,12,14,16)

lines(x_line,y_line, col= 'red',lwd=2,lty= 1)
dlnorm(x,meanlog =0,sdlog =1)

curve(dlnorm(x,meanlog = 0, sdlog =1),from =0, to =25)

set.seed(123)
n <- 1000
meanlog <- 0
sdlog <- 0.5

log_normal_data <- rlnorm(n, meanlog = meanlog, sdlog =sdlog)
log_normal_data
hist(log_normal_data,
     breaks = 30,
     main = "log norm distrbtion",
     xlab ="value",
     col ='blue',
     border='white')
lines(density(log_normal_data), col='red', lwd=2)
set.seed(1)

data<- rnorm(200, mean= 10, sd=3)
data

head(data)
hist(data,col='steelblue')

library(MASS)
fitdistr(data, "normal")








