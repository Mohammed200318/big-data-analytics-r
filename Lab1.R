# Set your working directory to the folder that contains the data files:
# setwd("path/to/big-data-analytics-r/data")
lab1<- read.table("lab1_01.txt", sep = "|", header= TRUE)
lab2<- read.table("lab1_02.txt", sep = "|", header= TRUE)
View(lab1)
head(lab1, n=10)
tail(lab2, n=10)
summary(lab1)
nlab1 <- lab1[,2:3]
View(nlab1)

dim(nlab1)
nrow(nlab1)
ncol(nlab1)
typeof(nlab1)
class(nlab1)

summary(nlab1)

cor(nlab1)

ls()
rm(lab1)
lab1 <- nlab1
save(lab1,lab2,file="labs.data")
rm(lab1,lab2)
ls()
levels <- c("Worst", "Bad" , "Mediocre" , "Good" , "Awesome")
ratings <- c("Worst", "Worst" , "Bad" , "Bad" , "Good" , "Bad" , "Bad")
critics <- c("Siskel", "Ebert" , "Rowen" , "Martin")
movies <- c("The undefeated", "Snakes on a Plane" , "Encino man" , "Casablance")
attendance <- c(15, 350 ,175,400)
reviewers <- c("Siskel", "Siskel" , "Ebert" ,"Ebert" , "Rowan" , "Martin","Rowan")

f <- factor(ratings , levels)
f
fl<- list(ratings1=ratings, critics1=critics, movies1= movies, attendance1=attendance)
fl[1]
fl[[1]]

mdat <- matrix(c(1:3, 11:13), nrow = 2, ncol=3,byrow=TRUE, dimnames = list(c("row1" , "row2"), c("c1" , "c2" , "c3")))
t <- table(ratings , reviewers)

std <- function(x) (sd(x))
v <- c(1:100)
std(v)