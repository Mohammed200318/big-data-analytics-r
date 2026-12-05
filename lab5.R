my_data <- data.frame(x = c(2, 4, 6, 8), y = c(3, 1, 4, 1))
my_data

with(my_data, x + y)

within(my_data, z<- x + y)

a <- c(0,0,0,1,1,2)
hist(a, freq=F)
hist(a, freq=T)

x<-c(18.42,31,25,76,22,34)
x2<-ifelse(x>=18 & x<=34 , "Young",ifelse(x>=35 & x<=64, "Adult", ifelse(x>=65,"old",NA)))

x2
cut(x,breaks=c(17,34,64,Inf))

cut(x,breaks=c(17,34,64,Inf),labels=c("Young","Adult","old"))

data1 <- seq(1,10, by=1)
data1
summary(data1)

data1cut<- cut(data1, breaks = c(0,1,2,3,5,7,8,10))

table(data1cut)
plot(data1cut)
