###################################################
# Lab: Naive Bayes Classifier  (data: sample1.csv)
# Goal: predict "Enrolls" for the last row (row 15),
#       whose Enrolls value is empty.
###################################################

# Set your working directory to the folder that contains the data files:
# setwd("path/to/big-data-analytics-r/data")
# --- Step 1: Read the data ---
sample <- read.table("sample1.csv", header = TRUE, sep = ",",
                     stringsAsFactors = TRUE)
sample

# --- Step 2: Split into training data (rows 1-14) and test data (row 15) ---
traindata <- droplevels(sample[1:14, ])
testdata  <- sample[15, ]
traindata
testdata

###################################################
# Part 1: Naive Bayes by hand
###################################################

# --- Step 3: Prior probabilities P(Yes), P(No) ---
tprior <- table(traindata$Enrolls)
tprior <- tprior / sum(tprior)
tprior

# --- Step 4: Conditional probabilities P(feature | Enrolls) ---
ageCounts <- table(traindata[, c("Enrolls", "Age")])
ageCounts <- ageCounts / rowSums(ageCounts)
ageCounts

incomeCounts <- table(traindata[, c("Enrolls", "Income")])
incomeCounts <- incomeCounts / rowSums(incomeCounts)
incomeCounts

jsCounts <- table(traindata[, c("Enrolls", "Jobsatisfaction")])
jsCounts <- jsCounts / rowSums(jsCounts)
jsCounts

desireCounts <- table(traindata[, c("Enrolls", "Desire")])
desireCounts <- desireCounts / rowSums(desireCounts)
desireCounts

# --- Step 5: Score for Yes and No for the test row ---
age    <- as.character(testdata$Age)
income <- as.character(testdata$Income)
js     <- as.character(testdata$Jobsatisfaction)
desire <- as.character(testdata$Desire)

prob_yes <- ageCounts["Yes", age] * incomeCounts["Yes", income] *
            jsCounts["Yes", js]   * desireCounts["Yes", desire] *
            tprior["Yes"]

prob_no  <- ageCounts["No", age]  * incomeCounts["No", income] *
            jsCounts["No", js]    * desireCounts["No", desire] *
            tprior["No"]

prob_yes
prob_no

# --- Step 6: Decision: the bigger score wins ---
max(prob_yes, prob_no)
ifelse(prob_yes > prob_no, "Yes", "No")

###################################################
# Part 2: Naive Bayes using the e1071 package
###################################################
# install.packages("e1071")   # run one time only
library(e1071)

model <- naiveBayes(Enrolls ~ Age + Income + Jobsatisfaction + Desire,
                    data = traindata)
model                      # shows the same priors and conditional tables

results <- predict(model, testdata)
results                    # should match the answer from Part 1

predict(model, testdata, type = "raw")   # probabilities for each class
