---
title: "R Notebook"
output: html_notebook
---

This is an [R Markdown](http://rmarkdown.rstudio.com) Notebook. When you execute code within the notebook, the results appear beneath the code. 

Try executing this chunk by clicking the *Run* button within the chunk or by placing your cursor inside it and pressing *Cmd+Shift+Enter*. 

```{r}
setwd("~/HomeWork/Practice")
```


```{r}
devtools::install_github("kassambara/datarium")
```

```{r}
data("marketing", package="datarium")
head(marketing)
```


```{r}
data("swiss")
head(swiss)
```

```{r}
data("Boston", package="MASS")
head(Boston)
```

### Chapter 3 Regression

Loading Required R packages
```{r}
library(tidyverse)
library(caret)
theme_set(theme_bw())
```
Preparing the data

```{r}
# Load the data
data("marketing", package = "datarium")
# Inspect th data
sample_n(marketing,3)
```

Split the data into training and test set
```{r}
set.seed(123)
training.samples <- marketing$sales %>% createDataPartition(p=0.8, list = FALSE)

train.data <- marketing[training.samples,]
test.data <- marketing[-training.samples,]
```
```{r}
summary(train.data)
dim(train.data)

dim(test.data)
```

Computing linear regression in r

```{r}
model <- lm(sales ~., data = train.data)
summary(model)

# Make predictios
predictions <- model %>% predict(test.data)

# Model Performance
# (a) Prediction error, RMSE
RMSE(predictions, test.data$sales)
# (b) R-square
R2(predictions, test.data$sales)

```

## Non-Linear Regression

```{r}
data("Boston", package = "MASS")
set.seed(123)

head(Boston)
```

```{r}
training1.samples <- Boston$medv %>% createDataPartition(p=0.8, list = FALSE)

train1.data <- Boston[training.samples,]
test1.data <- Boston[-training.samples, ]

ggplot(train1.data, aes(lstat, medv)) +
  geom_point() +
  stat_smooth()
```

Let's start with fitting a linear regression model
```{r}
model.lm <- lm(medv~lstat, data = train1.data)
summary(model.lm)
prediction <- model.lm %>% predict(test1.data)

data.frame(RMSE = RMSE(prediction, test1.data$medv),
           R2 = R2(prediction, test1.data$medv))
```

Let's visualize the data
```{r}
ggplot(train1.data, aes(lstat, medv)) +
  geom_point() +
  stat_smooth(method = lm, formula = y ~ x)
```


### Polynomial regression



medv = b0 + b1 ∗ lstat + b2 ∗ lstat2


```{r}
mod2 <- lm(medv ~ lstat + I(lstat*lstat), data = train1.data)
summary(mod2)
prediction2 <- mod2 %>% predict(test1.data)
data.frame(
  RMSE = RMSE(prediction2, test1.data$medv),
  R2 = R2(prediction2, test1.data$medv)
)
mod22 <- lm(medv ~ poly(lstat,2), data = train1.data)
summary(mod22)
prediction22 <- mod22 %>% predict(test1.data)
data.frame(
  RMSE = RMSE(prediction22, test1.data$medv),
  R2 = R2(prediction22, test1.data$medv)
)
```

```{r}
ggplot(train1.data, aes(lstat, medv)) +
  geom_point() +
  stat_smooth(method = lm, formula = y ~ poly(x,2))
```

```{r}
ggplot(train1.data, aes(lstat, medv)) +
  geom_point() +
  stat_smooth(method = lm, formula = y ~ (x + I(x*x)))
```


```{r}
mod6 <- lm(medv ~ poly(lstat, 6), data = train1.data)
summary(mod6)
```

As we can see in above model summary the polynomial term beyond 5 is not significant

Let's visualize model

```{r}
ggplot(train1.data, aes(lstat, medv)) +
  geom_point() +
  stat_smooth(method = lm, formula = y ~ poly(x,6))
```


```{r}
mod5 <- lm(medv ~ poly(lstat, 5), data = train1.data)
summary(mod5)
```


```{r}
ggplot(train1.data, aes(lstat, medv)) +
  geom_point() +
  stat_smooth(method = lm, formula = y ~ poly(x,5))
```



### Using log transformation

```{r}
mod.log <- lm(medv ~ log(lstat), data = train1.data)
summary(mod.log)
prediction.log <- mod.log %>% predict(test1.data)

data.frame(
  RMSE = RMSE(prediction.log, test1.data$medv),
  R2 = R2(prediction.log, test1.data$medv)
)
```

```{r}
ggplot(data = train1.data, aes(lstat, medv))+
  geom_point() +
  stat_smooth(method = lm, formula = y~log(x))
```

### Spline Regression

```{r}
library(splines)
knots <- quantile(train1.data$lstat, p = c(0.25, 0.5, 0.75))
model.spline <- lm(medv ~bs(lstat,knots=knots), data = train1.data)
summary(model.spline)
prediction.spline <- model.spline %>% predict(test1.data)

data.frame(
  RMSE = RMSE(prediction.spline, test1.data$medv),
  R2 = R2(prediction.spline, test1.data$medv)
)
```



```{r}
ggplot(train1.data, aes(lstat, medv)) + 
  geom_point() + 
  stat_smooth(method = lm, formula = y~bs(x,df=3))
```


### Generalized additive models

```{r}
library(mgcv)

model.additive <- gam(medv ~ s(lstat), data = train1.data)
summary(model.additive)

prediction.additive <- model.additive %>% predict(test1.data)

data.frame(
  RMSE = RMSE(prediction.additive, test1.data$medv),
  R2 = R2(prediction.additive, test1.data$medv)
)
```


```{r}
ggplot(train1.data, aes(lstat, medv)) +
  geom_point() +
  stat_smooth(method = gam, formula = y ~ s(x))
```


## Regression Model Accuracy Metrics

### Model performance metrics

In regression model, the most commonly known evaluation metrics include:

1. __R-squared (R2)__, which is the proportion of variation in the outcome that is explained by the predictor variables. In multiple regression models, R2 corresponds to the squared correlation between the observed outcome values and the predicted values by the model.
The Higer the R-squared, the better the model.

2. __Root Mean Squared Error (RMSE)__, which measures the average error performed by the model in the predicting the outcome for an observation. Mathematically, the RMSE is the square root of the mean squared error (MSE), which is the average squared difference between the observed actual outcome values and the values predicted by the model. So, MSE = mean((observeds - predicteds)^2) and RMSE = sqrt(MSE). The lower the RMSE, the better the model.

3. __Residual Standard Error (RSE)__, also known as the _model sigma_, is a variant of the RMSE adjusted for the number of predictors in the model. The lower the RSE, the better the model. In practice, the difference between RMSE and RSE is very small, particularly for large multivariate data.

4. __Mean Absolute Error (MAE)__, like the RMSE, the MAE measures the prediction error. Mathematically, it is the average absolute difference between obsered and predicted out-comes, MAE = mean(abs(observeds - predicteds)) . MAE is less sensitive to outliers compared to RMSE.

The problem with the above metrics, is that they are sensible to the inclusion of additional variables in the model, even if those variables don't have significant contribution in explaining the outcome. Put in other words, including additional variables in the model will always increase the R2 and reduce the RMSE. So, we need a more robust metric to guide the model choice.

Concerning R2, there is an adjusted version, called Adjusted R-squared, which adjusts the R2 for having too many variables in the model.

Additionally, there are four other important metrics - AIC, AICc, BIC and Mallows Cp - tha are commonly used for model evaluation and selection. These are an unbiased estimate of the model prediction error MSE. The lower these metrics, he better the model.


1. __AIC__ stands for (Akike's Information Criteria), a metric developeed by the Japanese Statistician, Hirotugu Akaike, 1970. The basic idea of AIC is to penalize the inclusion of additional variables to a model. It adds a penalty that increases the error when including additional terms. The lowwer the AIC, the better the model.


2. __AICc__ is a version of AIC corrected for small sample sizes.

3. __BIC__ (or Bayesian information criteria) is a variant of AIC with a strong penalty for including additional variables to the model.

4. __Mallows Cp__: Avariant of AIC developed by Colin Mallows.

Generally, most commonly used metrics, for measuring regression model quality and comparing models, are: Adjusted R2, AIC, BIC and Cp


In the following sections, we'll sho you how to compute these above mentioned metrics.


```{r}
library(modelr)
library(broom)
```

```{r}
# Load the data
data("swiss")

# Inspect the data
sample_n(swiss,3)
```


### Building regression models

We start by creating two models:

1. Model 1, including all predictors
2. Model 2, including all predictors except the variable _Examination_


```{r}
model.swiss.1 <- lm(Fertility~., data = swiss)
summary(model.swiss.1)
```

```{r}

data.frame(
  R2 = rsquare(model.swiss.1, data = swiss),
  RMSE = rmse(model.swiss.1, data = swiss),
  MAE = mae(model.swiss.1, data = swiss),
  AIC = AIC(model.swiss.1),
  BIC = BIC(model.swiss.1)
)
```


```{r}
model.swiss.2 <- lm(Fertility~. - Examination, data = swiss)

summary(model.swiss.2)
```


```{r}
data.frame(
  R2 = rsquare(model.swiss.2, data = swiss),
  RMSE = rmse(model.swiss.2, data = swiss),
  MAE = mae(model.swiss.2, data = swiss),
  AIC = AIC(model.swiss.2),
  BIC = BIC(model.swiss.2)
)
```

```{r}
glance(model.swiss.1)
glance(model.swiss.2)
```


Manual computation of R2, RMSE and MAE

```{r}
swiss %>% add_predictions(model.swiss.1) %>% summarise(
  R2 = cor(Fertility, pred)^2,
  MSE = mean(Fertility - pred)^2,
  RMSE = sqrt(MSE),
  MAE = mean(abs(Fertility - pred))
)
```


* __Comparing regression models performance__

```{r}
glance(model.swiss.1) %>% select(adj.r.squared, sigma, AIC, BIC, p.value)
```


```{r}
glance(model.swiss.2) %>% select(adj.r.squared, sigma, AIC, BIC, p.value)
```

From the output above, it can be seen that:

1. The two models have exactly the samed *Adjusted R2* (0.67), meaning that they are equivalent in explaining the outcome, here fertility score. Additionally, they have the same amount of *residual standard error* (RSE or sigma = 7.17). However, the model 2 is more simple than model 1 because it incorporates  less variables. All things equal, the simple model is always better in statistics.

2. The AIC and the BIC of the model 2 are lower than those of the model1. In model comparison strategies, the model with the lowest AIC and BIC score is preferred.

3. Finally, the F-statistic p.value of the model 2 is lower than the one of the model 1. This means that the model 2 is statistically more significant compared to model 1, which is consistent to the avove conclusion.


Note that, the RMSE and the RSE are measured in the same scale as the outcome variable.
Dividing the RSE by the average value of the outcome variable will give you the prediction error rate, which should be as small as possible:

```{r}
sigma(model.swiss.1)/mean(swiss$Fertility)
```

In our example the average prediction error rate is 10%

## Cross-validation

**Cross-validation** refers to a set of methods for measuring the performance of a given predictive model on new test data sets.

The basic idea, behind cross-validation techniques, consists of dividing the data into two sets:

1. The training set, used to train (i.e. build) the model;
2. and the testing set (or validation set), used to test (i.e. validate) the model by estimating the prediction error.

Cross-validation is also known as a _resampling method_ because it involves fitting the same statistical method multiple times using different subsets of the data.


1. The different cross-validation methods for assessing model performance. We cover the following approches:

    * validation set approach (or data split)
    * Leave On Out Cross Validation
    * k-fold Cross Validation
    * Repeated k-fold Cross Validation
 

## Model performance metrics

After building a model, we are interested in determining the accuracy of this model on predicting the outcome for new unseen observations not used to build the model. Put in other words, we want to estimate the prediction error.

To do so, the basic strategy is to:

1. Build the model on a training data set
2. Apply the model on a new test data set to make predictions
3. Compute the prediction errors


### Cross-validation methods

Briefly, cross-validation algorithms can be summarized as follow:

1. Reserve a small sample of the data set
2. Build (or train) the model using the remaining part of the data set 
3. Test the effectiveness of the model on the reserved sample of the data set. If the model works well on the test data set, then it's good.

The following sections describe the diffferent cross-validation techniques.


#### 1. The Validation set Approach

The validation set approach consists of randomly splitting the data into two sets: one set is used to train the model and the remaining other set is used to test the model.

The process works as follow:

1. Build (train) the model on the training data set
2. Appply the model to the test data set to predict the outcome of new unseen observations
3. Quantify the prediction error as the mean squared difference between the observed and the predicted outcome values.

The example below splits the swiss data set so that 80% is used for training a linear regression model and 20% is used to evaluate the model performance.

```{r}
# Split the data into training and test set 
set.seed(123)

training.samples <- swiss$Fertility %>%
  createDataPartition(p=0.8, list = FALSE)

train.swiss.data <- swiss[training.samples, ]
test.swiss.data <- swiss[-training.samples, ]

# Build the model

model.swiss.lm <- lm(Fertility ~ ., data = train.swiss.data)

# Make predictions and compute the R2, RMSE and MAE
predictions.swiss.lm <- model.swiss.lm %>%  predict(test.swiss.data)

data.frame(
  R2 = R2(predictions.swiss.lm, test.swiss.data$Fertility),
  RMSE = RMSE(predictions.swiss.lm, test.swiss.data$Fertility),
  MAE = MAE(predictions.swiss.lm, test.swiss.data$Fertility)
)
```


When comparing two models, the one that produces the lowest test sample RMSE is the preferred model.

The RMSE and the MAE are measured in the same scale as the outcome variable. Dividing the RMSE by the average value of the outcome variable will give you the prediction error rate, which sould be as small as possible:

```{r}
RMSE(predictions.swiss.lm, test.swiss.data$Fertility)/mean(test.swiss.data$Fertility)
```

Note that, the validation set method is only useful when you have a large data set that can be partitioned. A disadvantage is that we build a model on a fraction of the data set only, possibly leaving out some interesting information about data, leading to higher bias. Therefore, the test error rate can be highly variable, depending on which observations are included in the training set and which observation are included in the validation set.


#### 2. Leave one out cross validation - LOOCV

This method works as follows:
1. Leave out one data point and build the model on the rest of the data set
2. Test the model against the data point that is left out at step 1 and record the test error associated with the prediction
3. Repeat the process for all data points
4. Compoute the overall prediction error by taking the average of all these test error estimates recoreded at step3.

Practical example in R using the caret package:


```{r}
# Define training control
train.control <- trainControl(method = "LOOCV")

# Train the model

model.loocv <- train(Fertility ~., data = swiss, method = "lm", trControl = train.control)
# Summarize the results
print(model.loocv)
```


The advantage of the LOOCV method is that we make use all data points reducing potential bias.

However, the process is repeated as many times as there are data points, resulting to a higher exection time when n is extreamely large.

Additionally, we test the model performance against one data, point at each iteration. This might result to higher variation in the prediction error, if some data points are outliers. So, we need a good ratio of testing data points, a solution provided by the **k-fold cross-validation method**.

#### K-fold cross-validation

The k-fold cross validation method evaluates the model performance on different subset of the training data and then calculate the average prediction error rate. The algorithm is as follow:

1. Randomly split the data into k-subset (or k-fold) (for example 5 subsets)
2. Reserve on subset and train the model on all other subsets
3. Test the model on the reserved subset and record the prediction error
4. Repeat this procss untill each of the k subsets has served as the test set.
5. Compute the average of the k recorded errors. This is called the cross validation error serving as the performance metric for the model

K-fold cross-validation (CV) is a robust method for estimating the accuracy of a model.
The most obvious advantage of k-fold CV compared to LOOCV is computational. A less obvious but potentially more important advantage of k-fold CV is that it often fives more accurate estimates of the test error rate than does LOOCV


> In practice, one typically performs k-fold cross-validation using k = 5 or k = 10, as these values have been shown empirically to yield test error rate estimates that suffer neither from excessively high bias nor from very high variance.

The following example uses 10-fold cross validation to estimate the prediction error. Make sure to set seed for reproducibility.


```{r}
# Define training control
set.seed(123)

train.control <- trainControl(method = "cv", number = 10)

# Train the model
model.cv <- train(Fertility~., data = swiss, method = "lm", trControl = train.control)

# Summarize the results
print(model.cv)
```

#### 4. Repeated K-fold cross-validation

The process of splitting the data into k-folds can be repeated a number of times, this is called repeated k-fold cross validation.


### Bootstrap procedure

The bootstrap method is used to quantify the uncertainty with a given statistical estimator or with a predictive model.

It consists of randomly selecting a sample of n observations from the original data set. This subset, called bootstrap data set is then used to evaluate the model.

This procedure is repeated a large number of times and the standard error of the bootstrap estimate is then calculated. The results provide an indication of the variance of the model performance.

Note that, the sampling is performed with replacement, which means that the same observation can occur more than once in the boostrrap data set.

#### Evaluating a predictive model performance


```{r}
# Define training control

train.control.bootstrap <- trainControl(method = "boot", number = 100)

model.bootstrap <- train(Fertility ~., data = swiss, method = "lm", trControl = train.control.bootstrap)

# Summarize the results
print(model.bootstrap)
```


### Quantifying an estimator uncertainty and confidence intervals

The bootstrap approach can be used to quantify the uncertainty (or standard error) associated with any given statistical estimator.

For example, you might want to estimate the accuracy of the linear regression beta coefficients using bootstrap method.

The different steps are as follows:

1. Create a simple function, model_coef(), that takes the **swiss** data set as well as the indices for the observations, and returns the regression coefficients.
2. Apply the function boot_fun() to the full data set of 47 observations in order to compute the coefficients

We start by creating a function that retrns the regression model coefficeients:


```{r}
model_coef <- function(data, index) {
  coef(lm(Fertility~., data = data, subset = index))
}

model_coef(swiss, 1:47)
```


```{r}
library(boot)
boot(swiss, model_coef, 500)
```

In the output above,

* **original** column corresponds to the regression coefficients. The associated standard errors are given in the column **std.error** .

* **t1** corresponds to the intercept, **t2** conrresponds to *Agriculture** and so on ..

For example, it can be observe that, the standard error (SE) of the regression coefficient associated with **Agriculture** is 0.06

Note that, the standard errors measure the variability/accuracy of the beta coefficients. It can be used to compute the confidence intervals of the coefficients.

For example, the 95% confidence interval for a given coefficient b is defined as **b+/-1.96\*SE(b)**,
where:

* The lower limits of b = b-1.96\*SE(b) = -0.172 - (1.96\*0.0680) = -0.306(for Agriculture variable)
* The Upper limits of b = b+1.96\*SE(b) = -0.172 + (1.96\*0.0680) = -0.03743121(for Agriculture variable)

That is, there is approximately a 95% chance that the interval[-0.306,-0.036] will contain the true value of the coefficient.

Using the standard lm() function gives a slightly different standard errors, because the linear model make some assumptions about the data:


```{r}
summary(lm(Fertility ~., data = swiss))$coef

```


The bootstrap approach does not rely on any of these assumptions made by the linear model and so it is likely giving a more accurate estimate on the coefficients standard errors than tis the summary() function.


## Model Selection

## Best Subsets Regression

```{r}
library(tidyverse)
library(caret)
library(leaps)
```


### Computing best subset regression

The R function regsubsets() [leaps package] can be used to identify different best models of different sizes.

You need to specify the option **nvmax**, which represents the maximum number of predictors to incorporate in the mode. For example, if nvmax = 5, the function will return up to the best 5-variables model, that is, it returns the best 1-varable model, the best 2-variables model, .., the best 5-variables models.

In our example, we have only 5 predictor variables in the data. So, we'll use nvmax = 5




```{r}
models.regsubsets <- regsubsets(Fertility~., data= swiss, nvmax = 5)
summary(models.regsubsets)
```


### Model selection criteria: Adjusted R2, Cp and BIC

The **summary()** function returns some metrics - Adjusted R2, Cp and BIC allowing us to identify the best overall model, where best is defined as the model that maximize the adjusted R2 and minimize the prediction errors

The adjusted R2 represents the proportion of variation, in the outcome, that are explained by variation in predictors values. The higher the adjusted R2, the better the model.

The best model, according to each of these metrics, can be extracted as follow:


```{r}
res.sum <- summary(models.regsubsets)

data.frame(
  Adj.R2 = which.max(res.sum$adjr2),
  CP = which.min(res.sum$cp),
  BIC = which.min(res.sum$bic)
)

```



There is no single correct solution to model selection, each of these criteria will lead to slightly different models.


Remembert that, 

>"all models are wrong, some models are useful"

So, we have different "best" models depending on which metrics we consider. We need additonal strategies.

Note also that the adjusted R2, BIC and Cp are calculated on the training data that have been used to fit the model. This means that, the model selection, using these metrics, is possibly subject to overfitting and may not perform as well when applied to new data.

A more rigorous approach is to select a models based on the prediction error computed on a new test data usin k-fold cross-validation techniques

### K-fold cross-validation 

Here, we'll follow the procedure below:

1. Extract the different model formulas from the models object
2. Train a linear model on the formula using k-fold cross-validation(with k=5) and compute the prediction error of each model

We start by defining two helper function:

1. get_model_formula(), allowing to access easily the formula of the models returned by the function **regsubsets()**.


```{r}
#id: model id
#object: regsubsets object
#data: data used to fit regsubsets

get_model_formula <- function(id, object){
  models <- summary(object)$which[id,-1]
  #get outcome variable
  
  form <- as.formula(object$call[[2]])
  outcome <- all.vars(form)[1]
  #Get model predictors
  predictors <- names(which(models == TRUE))
  predictors <- paste(predictors, collapse = "+")
  # Build model formula
  as.formula(paste(outcome, "~", predictors))
}
```


```{r}
get_model_formula(3,models.regsubsets)

```


2. get_cv_error(), to get the cross-validation (CV) error for a given model:

```{r}
get_cv_error <- function (model.formula, data){
  set.seed(1)
   train.control <- trainControl(method = "cv", number = 5)
   cv <- train(model.formula, data = data, method = "lm", trControl = train.control)
   cv$results$RMSE
}
```

Use the above defined method to compute the prediction error


```{r}
# Compute cross-validation error

model.ids <- 1:5
cv.errors <- map(model.ids, get_model_formula, models.regsubsets) %>%
  map(get_cv_error, data = swiss) %>%
  unlist()
cv.errors

```

```{r}
# Select the model that minimize the CV error
which.min(cv.errors)

```

It can be seen that the model with 4 variables is the best model. It has the lower prediction error. The regression coefficients of this model can be extracted as follow:

```{r}
coef(models.regsubsets, 4)
```


## Stepwise Regression

1. **Forward selection**: Which starts with no predictors in the model, Iteratively adds the most contributive predictor, and stops when the improvement is no longer statistically significant.

2. **Backwoard selection(or backward elimination)**: which starts with all predictors in the model (full model), iteratively removes the least contributive predictors, and stops when you have a model where all predictors are statistically significant.

3. **Stepwise selection (or sequential replacement)** which is a combination of forward and backward selections. you start with no predictors, then sequentially add the most contributive predictors (like forward selection). After adding each new variable, remove any variables that no longer provide and improvement in the model fit

```{r}
library(tidyverse)
library(caret)
library(leaps)
```


### Computing setpwise regression

```{r}
library(MASS)
# Fit the full model
full.model <- lm(Fertility ~., data = swiss)

# Stepwise regression model
step.model <- stepAIC(full.model, direction = "both", trace = FALSE)

summary(step.model)
```


## Penalized Regression: Ridge, Lasso and Elastic Net


### Shrinkage methods

### Ridge regression

Ridge regression shrinks the regression coefficients, so that varibles, with minor contribution to the outcome, have their coefficients close to zero.

The shrinkage of the coefficients is achieved by penalizing the regression model with a penalty term called **L2-norm**, which is the sum of the squared coefficients.

The amount of the penalty can be fine-tuned using a constant called lambda . Selecting a good value for lambda is critical

When lambda = 0, the penalty term has no effect, and ridge regression will produce the calssical least square coefficients. However, as lambda increases to infinite, the impact of the shrinkage penalty grows, and the ridge regression coefficients will get close zero.

> Note that, in contrast to the ordinary least square regression, ridge regression is highly affected by the scale of the predictors. Therfore, it is better to standardize (i.e., scale) the predictors before applying the ridge regression, so that all the predictors are on the same scale.

The standardization of a predictor x, can be achieved using the formula x` = x/sd(x), where sd(x) is the stadard deviation of . The consequence of this is that, all standardized predictors will have a standard deviation of one allowing the final fit to not depend on the scale on which the predictors are measured.

One important advantage of the ridge regression, is that it still perfroms will, compared to the ordinary least square method, in a situation where you have a large multivariate data with the number of predictors (p) larger than the number of observations (n).

One disadvantage of the ridge regression is that, it will included all the predictors in the final model, unlike the stepwise regression methods, which will genrally select models that involve a reduced set of variables.

Ridge regression shrinks the coefficients towards zero, but it will not set any of them exactly to zero. The lasso regression is an alternative that overcomes this drawback.


### Lasso regression

Lasso stands for **Least Absolute Shrinkage and Selection Operator**. It shrinks the regression coefficients toward zero by penalizing the regression model with a penalty term called **L1-norm**, which is the sum of the absolute coefficients.

In the case of lasso regression, the penalty has the effect of forcing some of the coefficient estimates, with a minor contribution to the model, to be ecactly equal to zero. This means that, lasso can be also seen as an alternative to the subset selection methods for performing variable selection in order to reduce the complexity of the model.

As in ridge regression, selecting a good value of lambda for the lasso is critical.

One obvious advantage of lasso regression over ridge regression, is that it produces simpler and more interpretable models that incorporate only a reduced set of the predictors. However, neither ridge regression nor the lasso will universally dominate the orther.

Generally, lasso mght perform better in a situation where some of the predictors have large coefficients, and the remaining predictors have very small coefficients.

Ridge regression will perform better when the outcome is a function of many predictors, all with coefficents of roughly equal size.

Cross-validation methods can be used for identifying which of these two techniques is better on a particular data set.



### Elastic Net

Elastic Net produces a regression model that is penalized with both the **L1-norm** and **L2-norm**. The consequence of this is to effectively shrink coefficents (Like in ridge regression) and to set some coefficients to zero (as in LASSO).

#### Loading required R packages


```{r}
library(tidyverse)
library(caret)
library(glmnet)

```


Preparing the data

We'll use the Boston data set [in MASS package], for predicting the median house value(mdev), in Boston Suburbs, based on multiple predictor variables.


```{r}
# Load the data
data("Boston", package = "MASS")

# Split the data into training and test set
set.seed(123)
boston.samples <- Boston$medv %>%
  createDataPartition(p=0.8, list = FALSE)

train.boston.data <- Boston[boston.samples, ]
test.boston.data <- Boston[-boston.samples, ]
```


#### Computing penalized linear regression

You need to create two objects:

* y for storing the outcome variable
* x for holding the predictor variables.

```{r}
x <- model.matrix(medv~., train.boston.data)[,-1]
# Outcome variable
y <- train.boston.data$medv
```

We'll use the R function glmnet() fro computing penalized linear regression models.


```{r}
glmnet(x,y, alpha = 1, lambda = NULL)
```

* x: matrix of predictor variables
* y: the response or outcome variable, which is a binary variable.
* alpha: the elasticnet mixing parameter. Allowed values include:
   - "1": for lasso regression
   - "0": for ridge regression
   - a valued between 0 and 1 (say 0.25) for elastic net regression.
   - lambda: a numeric value defining the amount of shrinkage. Should be specify by analyst


In penalized regression, you need to specify a constant lambda to adjust the amount of the coefficent shrinkage. The best lambda for your data, can be defined as the lambda that minimize the cross-validation prediction error rate. This can be determined automatically using the function cv.glmnet().

>In the following section, we start by computing ridge, lasso and elastic net regresion models. Next, we'll compare the different models in order to choose the best one for our data
The best model is defined as the model that has the lowest prediction error, RMSE

Computing ridge regression

```{r}
# Find the best lambda using cross-validation
set.seed(123)
cv <- cv.glmnet(x,y, alpha = 0)

# Display the best lambda value
cv$lambda.min
```


```{r}
# Fit the final model on the training data
model.ridge <- glmnet(x,y, alpha = 0, lambda = cv$lambda.min)

# Display regression coefficients
coef(model.ridge)

```



```{r}
# Make predictions on the test data
x.test <- model.matrix(medv~., test.boston.data)[,-1]
predictions.ridge <- model.ridge %>% predict(x.test) %>% as.vector()

# Model performance metrics

data.frame(
  RMSE = RMSE(predictions.ridge, test.boston.data$medv),
  Rsquare = R2(predictions.ridge, test.boston.data$medv)
)
```

> Note that by default, the function glmnet() standardizes variables so that their scales are comparable. However, the coefficients are always returned on the original scale.

Computing lasso regression

The only difference between the R code used for ridge regression is that for lasso regression you need to specify the argument alpha = 1 instead of alpha - 0 


```{r}
# Find the best lambda using cross-validation
set.seed(123)
cv <- cv.glmnet(x,y,alpha = 1)
# Display the best lambda value
cv$lambda.min
```

```{r}
# Fit the final model on the training data
model <- glmnet(x,y, alpha = 1, lambda = cv$lambda.min)
#Display regression coefficients
coef(model)
```


```{r}
# Make predictions on the test data
x.laso.test <- model.matrix(medv ~., test.boston.data)[,-1]
predictions.lasso <- model %>% predict(x.test) %>% as.vector()

# Model performance metrics
data.frame(
  RMSE = RMSE(predictions.lasso, test.boston.data$medv),
  Rsquare = R2(predictions.lasso, test.boston.data$medv)
)
```

### Computing elastic net regression

The elastic net regression can be easily computed using the caret workflow, which invokes the glmnet package.

We use caret to automatically select the best tuning parameters alpha and lambda. the caret packages tests a range of possible alpha and lambda values, then selects the best values fro lambda and alpha, resulting to a final modl that is an elastic net modle.

Here, we'll test the combination of 10 different values for alpha and lambda. This is specified using the option tuneLength.

The best alpha and lambda values are those values that minimize the cross-validation error


```{r}
# # Build the model using the training set
# set.seed(123)
# model.elastic <- train(
#   medv ~., data = train.boston.data, method = "glmnet",
#   trcontrol = trainControl("cv", number = 5),
#   tuneLength = 10
# )
# 
# # Best tuning parameter
# model.elastic$bestTune
```


## Principal Component and Partial Least Squares Regression


### Principal component regression

The principal component regression(PCR) first applies Principal Component Analysis on the data set to summarize the original predictor variables into few new variables also known as principal component (PCs), which are a linear combination of the original data.

These PCs are then used to build the linear regression model. The number of principal components, to incorporate in the model, is chosen by corss-validation (cv). Note that, PCR is suitable when the data set contains highly correlated predictors.

### Partial least squares regression

A possible drawback of PCR is that we have no guarantee that the selected principal components are associated with the outcome. Here, the selection of the principal components to incorporate in the model is not supervised by the outcome variable.

An alternative to PCR is the **Partial Least Squares** (PLS) regression, which identifies new principal components that not only summarizes the original predictors, but also that are related to the outcome. These components are then used to fit the regression model. So compared PCR, PLS uses a dimension reduction strategy that is supervised by the outcome.

Like PCR, PLS is convenient for data with highly-correlated predictors. The number of PCs used in PLS is generally chosen by cross-validation. Predictors and the outcome variables should be generally standardized, to make the variables comparable.


### Loading required R packages

* tidyverse for easy data manipulation and visualization
* caret for easy machine learning workflow
* pls, for computing PCR and PLS

```{r}
library(tidyverse)
library(caret)
library(pls)
```


### Preparing the data

We'll use the boston data set

#### Computing principal component regression


```{r}
# Build the model on training set

set.seed(123)

model.pc <- train(
  medv~., data = train.boston.data, method = "pcr",
  scale = TRUE,
  trControl = trainControl("cv", number = 10),
  tuneLength = 10
)

# Plot model RMSE vs different values of components

plot(model.pc)

#Print the best tunning parameter ncomp that 
# minimize the cross-validation error, RMSE
model.pc$bestTune
```



```{r}
summary(model.pc$finalModel)
```

```{r}
# Make predictions
predictions.pc <- model.pc %>% predict(test.boston.data)
# Model performance metrics

data.frame(
  RMSE = caret::RMSE(predictions.pc, test.boston.data$medv),
  Rsquare = caret::R2(predictions.pc, test.boston.data$medv)
)
```

The plot shows the prediction error made by the model acccording to the number of principal components incorporated in the model.

Our analysis shows that, choosing five principal components (ncomp = 5) gives the smallest prediction error RMSE.

The **summary()** function also provides the percentage of variance explained in the predictors(x) and in the outcome (medv) using different numbers of components.

For example, 80.94% of the variation (or information) contained in the predictors are captured by 5 components (ncomp = 5). Additionally, setting ncomp = 5, captures 71% of the information in the outcome variable (medv), which is good

> Taken together, cross-validation identifies ncomp - 5 as the optimal number of PCs that minimize the prediction error (RMSE) and explains enough variation in the predictors and in the outcome



### Computing partial least squares


```{r}
# Build the model on training set
set.seed(123)
model.pls <- train(
  medv~., data = train.boston.data, method = "pls",
  scale = TRUE,
  trControl = trainControl("cv", number = 10),
  tuneLength = 10
)

# Plot model RMSE vs Different values of components
plot(model.pls)
```


```{r}
model.pls$bestTune
```

```{r}
summary(model.pls$finalModel)
```

```{r}
#Make predictions
predictions.pls <- model.pls %>% predict(test.boston.data)

# Model performance metrics

data.frame(
  RMSE = caret::RMSE(predictions.pls, test.boston.data$medv),
  Rsquare = caret::R2(predictions.pls, test.boston.data$medv)
)
```


The optimal number of principal components included in the PLS model is 9. This captures 90% of the variation in the predictors and 75% of the variation in the outcome variable (medv).

In our example, the cross-validation error RMSE obtained with the PLS model is lower than the RMSE obtained using the PCR method. So, the PLS model is the best model, for explaining our data, compaed to the PCR model.





# Classification

In this part, we'll comver the follwing topics:

* Logistic regression, for binary classification tasks
* Stepwise and penalized logistic regression for vaiable selections
* Logistic regression assumptions and diagnostics
* Multinomial logistic regression, and extension of the logistic regression for multiclass classification tasks
* Discriminant analysis, for binary and multiclass classification problems
* Naive bayse classifier
* Suppport vector machines
* Classification model evaluation

Most of the classification algorithms computes the probability of belonging to a given class.

Observations are then assigned to the class that have the highest probability score.

Generaly, you need to decide a probability cutoff above which you consider the an observation as belonging to a given class.


Dataset will be using 

1. PimaIndiansDiabetes2 data set

The Pima Indian Diabetes data set is available in the mlbench package. It will be used for binary classification.

```{r}
# Load the data set
data("PimaIndiansDiabetes2", package = "mlbench")

# Inspect the data
head(PimaIndiansDiabetes2,4)
```

```{r}
str(PimaIndiansDiabetes2)
```

The data contains 768 individuals (female) and 9 clinical variables for predictin the probability of individuals in being diabete-positive or negative:

| Column Names | Description |
| ------------ | ----------- |
| pregnant | 	Number of times pregnant |
| glucose | 	Plasma glucose concentration (glucose tolerance test) |
| pressure | 	Diastolic blood pressure (mm Hg) |
| triceps | 	Triceps skin fold thickness (mm) |
| insulin | 	2-Hour serum insulin (mu U/ml) |
| mass | 	Body mass index (weight in kg/(height in m)\^2) |
| pedigree | 	Diabetes pedigree function |
| age | 	Age (years) |
| diabetes | 	Class variable (test for diabetes) |


Performing the following steps might improve the accuracy of your model

* Remove potential outliers
* Make sure that the predictor variables are normally distributed. If not, you can use log, root, Box-Cox transformation.
* Remove highly correlated predictors to minimize overfitting. The presence of highly correlated predictors might lead to an unstable model solution

```{r}
set.seed(123)

training.Pima.samples <- PimaIndiansDiabetes2$diabetes %>%
  createDataPartition(p = 0.8, list = FALSE)

train.pima.data <- PimaIndiansDiabetes2[training.Pima.samples, ]
test.pima.data <- PimaIndiansDiabetes2[-training.Pima.samples, ]
```


### Computing logistic regression

```{r}
# Fit the model
model.lr.pima <- glm(diabetes~., data = train.pima.data, family = binomial)

# Summarize the model
summary(model.lr.pima)

## Make predictions

probabilities <- model.lr.pima %>% predict(test.pima.data, type = "response")
predicted.classes <- ifelse(probabilities > 0.5, "pos", "neg") 
# predicted.classes
# Model accuracy
mean(predicted.classes == test.pima.data$diabetes)
```



#### Simple logistic regression

The simple logistic regression is used to predict the probability of class membership based on one single predictor variable.

The following R code builds a model to predict the probability of being  diabetes-positive based on the plasma glucose concentration:

```{r}
model.logit.simple <- glm(diabetes ~ glucose, data = train.pima.data, family = binomial)
summary(model.logit.simple)
```

The output above shows the estimate of the regression beta coefficients and their significance levels. The intercept (b0) is -5.55 and the coefficient of glucose variable is 0.039.

The logistic equation can be written as p = exp(-5.55 + 0.039*glucose)/[1+exp(-5.55+0.039*glucose)]. Using this formula, for each new glucose plasma concentration value, you can predict the probability of the individuals in bein diabetes positive.

Predictions can be easily made using the function predict(). Use the option type = "response" to directly obtain the probabilities

```{r}
newdata <- data.frame(glucose = c(20,190))
probabilities <- model.logit.simple  %>% predict(newdata, type = "response")
predicted.classes <- ifelse(probabilities > 0.5, "pos", "neg")
predicted.classes
```

```{r}
train.pima.data %>%
  mutate(prob = ifelse(diabetes == "pos", 1, 0)) %>%
  ggplot(aes(glucose,prob)) +
  geom_point(alpha = 0.2) +
  geom_smooth(method = "glm", method.args = list(family = "binomial"))+
  labs(
    title = "Simple Logistic Regression Model",
    x = "Plasma Glucose Concentration",
    y = "Probability of being diabetes-pos"
  )
```



```{r}
plot(model.logit.simple)
```




# Stepwise Logistic Regression

**Stepwise logistic regression** consists of automatically selecting a reduced number of predictor variables for building the best performing logistic regression model.


Data set: **PimaIndiansDiabetes2**


Quick start R code

```{r}
library(MASS)
# Fit the model

removed.missing.data <- na.omit(train.pima.data)
model <- glm(diabetes ~ ., data = removed.missing.data , family = binomial) %>% stepAIC(trace = FALSE)

summary(model)

removed.missing.data.from.test <- na.omit(test.pima.data)

probabilities.step <- model %>% predict(removed.missing.data.from.test, type = "response")
predicted.classes.step.logit <- ifelse(probabilities.step > 0.5, "pos", "neg")

#Model Accuracy
mean(predicted.classes.step.logit == removed.missing.data.from.test$diabetes)
```

```{r}
df <- data.frame("Predicted" = predicted.classes.step.logit)
(df$Predicted == test.pima.data$diabetes)
```



## Penalized logistic regression

**Penalized logistic regression** imposes a penalty to the logistic model for having too many variables. This results in shrinking the coefficients of the less contributive variables toward zero. This is also know as **regularization**.
The most commonly used penalized regression include

* **Ridge regression**: variables with minor contribution have their coefficients close to zero.
However, all the variables are incorporated in the model. This is useful when all variables need to be incorporated in the model according to domain knowledge.

* **lasso regression**: the coefficients of some less contributive variables aer forced to be exactly zero. Only the most significant variables ae kept in the final model.

* **elastic net regression**: the combination of ridge and lasso regression. It shrinks some coefficients toward zero (like ridge regerssion) and set some coefficients to exactly zero (like lasso regression)


Required packages

```{r}
library(tidyverse)
library(caret)
library(glmnet)
```

Preparing the data

Data set: PimaIndiansDiabetes2

```{r}
# Load the data and remove NAs
Pima.Indians.data <- na.omit(PimaIndiansDiabetes2)
# Inspect the data
sample_n(Pima.Indians.data, 3)

# Split the data into training and test set
set.seed(123)

training.samples <- Pima.Indians.data$diabetes %>%
  createDataPartition(p = 0.8, list = FALSE)

train.pima.indians <- Pima.Indians.data[training.samples, ]
test.pima.indians <- Pima.Indians.data[-training.samples, ]
```

Additional data preparation

The R function model.matrix() help to create the matrix of predictors and also automatically converts categorical predictors to appropriate dummy variables, which is required for the glmnet() function.

```{r}
# Dummy code categorical predictor variables
x <- model.matrix(diabetes ~., train.pima.indians)[,-1]

# Convert the outcome (class) to a numerical variable
y <- ifelse(train.pima.indians$diabetes == "pos", 1, 0)
```



We'll use the R function glmnet() for computing penalized logistic regression.

The simplified format is as follow:


```{r}
library(glmnet)
glmnet(x, y, family = "binomial", alpha = 1, lambda = NULL)
```


```{r}
set.seed(123)
cv.lasso <- cv.glmnet(x,y, alpha = 1, family = "binomial")
# cv.lasso
# summary(cv.lasso)
# Fit the final model on the training data
model.logit.lasso <- glmnet(x,y, alpha = 1, family = "binomial", lambda = cv.lasso$lambda.min)

# Display regression coefficients
coef(model.logit.lasso)

# Make predictions on the test data
x.test <- model.matrix(diabetes~., test.pima.indians)[,-1]
probabilities.logit.lasso <- model.logit.lasso %>% predict(newx = x.test)
predict.classess.logit.lasso <- ifelse(probabilities.logit.lasso > 0.5, "pos", "neg")

#Model accuracy
observed.classes <- test.pima.indians$diabetes
mean(predict.classess.logit.lasso == observed.classes)
```

```{r}
plot(cv.lasso)
```


The plot displays the cross-validation error according to the log of lambda. The left dashed vertical line indicates that the log of the optimal value of lambda is approximately -5, which is the one that minimizes the prediction error. This lambda value will give the most accurate model. The exact value of lambda can be viewed as follow:

```{r}
cv.lasso$lambda.min
cv.lasso$lambda.1se
```

Using lambda.min as the best lambda, gives the following regression coefficients:
```{r}
coef(cv.lasso, cv.lasso$lambda.min)
```

```{r}
coef(cv.lasso, cv.lasso$lambda.1se)
```



### Logistic Regression Assumptions and Diagnostics


The logistic regression method assumes that:

* The outcome is a binary or dichotomous variable like yes vs no, positive vs negative, 1 vs 0.
* there is alineare relationship between the logit of the outcome and each predictor variables. Recall that the outcome and each predictor variables. Recall that the logit function is logit(p) = log(p/(1-p)), where p is the probabilities of the outcome

* There is no influential value (extreame values or outliers) in the continuous predictors
* There is no high intercorrelation (i.e. multicollinearity) among the predictors.

Loading reequired R packages

```{r}
library(tidyverse)
library(broom)
theme_set(theme_classic())
```

```{r}
PimaIndiansDiabetes2.cleaned <- na.omit(PimaIndiansDiabetes2)
# Fit the logistic regression model
model.pima.logit2 <- glm(diabetes~., data = PimaIndiansDiabetes2.cleaned, family = binomial)
# Predict the probability (p) of diiabete positivity
probabilities.pima.logit <- predict(model.pima.logit2, type = "response")
predicted.pima.classes <- ifelse(probabilities.pima.logit > 0.5, "pos", "neg")
head(predicted.pima.classes)
```


```{r}
# train.pima.indians
mydata <- PimaIndiansDiabetes2.cleaned  %>%
  dplyr::select_if(is.numeric)
predictors <- colnames(mydata)
# Bind the logit and tidying the data for plot
model.pima.logit <- mydata %>%
  mutate(logit = log(probabilities.pima.logit/(1-probabilities.pima.logit))) %>%
  gather(key = "predictors", value = "predictor.value", -logit)
```
```{r}
ggplot(model.pima.logit, aes(logit, predictor.value)) +
  geom_point(size = 0.5, alpha = 0.5) +
  geom_smooth(method = "loess") +
  theme_bw() +
  facet_wrap(~predictors, scales = "free_y")
```

### Influential values

Influential values are extreme individual data points that can alter the quaity of the logistic regression model.
The most extreme values in the data can be examined by visualizing the Cook's distance values.

Here we label the top 3 largest values:

```{r}
plot(model.pima.logit2, which = 4, id.n = 3)
```

Note that, not all outliers are influential observations. To check kwhether the data contains potential influential observations, the standardized residual error can be inspected. Data points with an absolute standardized residuals above 3 represent possible outliers and may deserve closer attention.

The following R code computes the standardized residuals (.std.resid) and the Cook's distance (.cooksd) using the R function augment()[broom package].


```{r}
# Extract model results

model.pima.logit.data <- augment(model.pima.logit2) %>%
  mutate(index = 1:n())
```

The data for the top 3 largest values, according to the Cook's distance, can be displayed as follow:

```{r}
model.pima.logit.data %>% top_n(3, .cooksd)

```

Plot the standardized residuals:

```{r}
ggplot(model.pima.logit.data, aes(index, .std.resid)) +
  geom_point(aes(color = diabetes), alpha = 0.5) +
  theme_bw()
```


Filter potential influential data points with abs(.std.res) > 3

```{r}
model.pima.logit.data %>% filter(abs(.std.resid) > 3)
```
> There is no influential observation in our data.

When we have outliers in a continuous predictor, potential solutions include:

* Removing the concerned records
* Transform the data into log scale
* Use non parameteric methods

### Multicollinearity

Multicollinearity corresponds to a situation where the data contain highly correlated predictor variables.

Multicollinearity is an important issue in regression analysis and should be fixed by removing the concerned variables. It can be assessed using the R function vif()

```{r}
car::vif(model.pima.logit2)
```

As a rule of thumb, a VIF value that exceeds 5 or 10 indicates a problematic amount of collinearity. In our example there is no collinearity: all variables have a value of VIF well below 5.


## Multinomial logistic regression

The **multinomial logistic regressin** is an extension of the logistic regression for multclass classifcation tasks. It is used when the outcome involves more than two classes.

Loading required R packages
```{r}
library(tidyverse)
library(caret)
library(nnet)
```

### Preparing the data

We'll use the iris data set

```{r}
# Load the data
data("iris")
# Inspect the data
sample_n(iris,3)

# Split the data into training and test set
set.seed(123)
training.samples.iris <- iris$Species %>% createDataPartition(p=0.8, list = FALSE)
train.iris.data <- iris[training.samples.iris,]
test.iris.data <- iris[-training.samples.iris,]
```


### Computing multinomial logistic regression
```{r}
# Fit the model
model <- nnet::multinom(Species ~., data = train.iris.data)
# Summarize the model
summary(model)

# Make predictions

predicted.species <- model %>% predict(test.iris.data)
head(predicted.species)
# Model accuracy
mean(predicted.species == test.iris.data$Species)
```

## Discriminant Analysis

The following discriminant analysis methods will be described:

* Linear discriminant analysis (LDA): Uses linear combinations of predictors to predict the class of a given observation. Assumes that the predictor variables (p) are normally distributed and the classes have identical variances (for univariate analysis, p = 1) or identical covariance matrices (for multvariate analysis, p > 1).

* Quadratic discriminant analysis (QDA): More flexible than LDA. Here, there is no assumption that the covariance matrix of classes is the same

* Mixture discriminant analysis (MDA): Each class is assumed to be a Gaussian mixture of subclasses.

* Flexible Discriminant Analysis (FDA): Non-linear combination of predictors is used such as splines.

* Regularized discriminant analysis (RDA): Regularization (or shrinkage) improves the estimate of the covariance matrices in situation where the number of predictors is larger than the number of samples in the training data. This leads to an improvement of the discriminant analysis.

### Loading required R packages

```{r}
library(tidyverse)
library(caret)
theme_set(theme_classic())
```


### Preparing the data
1. Split the data

```{r}
# Lodd the data
data("iris")
# Split the data into training and test set
set.seed(123)
training.samples.iris <- iris$Species %>%
  createDataPartition(p=0.8, list = FALSE)

train.data.iris <- iris[training.samples.iris, ]
test.data.iris <- iris[-training.samples.iris, ]
```

2. Normalize the data. Categorical 

```{r}
# Estimate preprocessing parameters
preproc.pram <- train.data.iris %>%
  preProcess(method = c("center", "scale"))

# Transform the data using the estimated parameters
train.transformed <- preproc.pram %>% predict(train.data.iris)
test.transformed <- preproc.pram %>% predict(test.data.iris)
```


Before performing LDA, consider:
* Inspecting the univariate distribution of each variable and make sure that they are normally distribute. If not, you can transform them using log and root for exponential distributions and Box-Cox for skewed distributions.

*removing outliers from your data and standardize the variables to make their scale comparable.

## R code
```{r}
library(MASS)

# Fit the model
model.lda <- lda(Species ~., data = train.transformed)
# Make predictions
predictions <- model.lda %>% predict(test.transformed)

# Model accuracy
mean(predictions$class == test.transformed$Species)
```

```{r}
model.lda
```

```{r}
summary(model.lda)
```


LDA determines group means and computes, for each individual, the probability of belonging to the different groups. The individual is then affected to the group with the highest probability score.

The **lda()** outputs contain the following elements:
* **prior probabilities of groups**: the proportion of training observation in each group. For example, there are 33% of the training observations in the setosa group
* **Group means**: group center of gravity. Shows the mean of each variable in each group.
* **Coefficients of linear discriminants**: Shows the linear combination of predictor variables that are used to form the LDA decisionrule. For example

LD1 = 0.01\*Sepal.Length + 0.64\*Sepal.Width - 4.08\*Petal.Length = 2.3\*Petal.Width
LD2 = 0.03\*Sepal.Length + 0.89\*Sepal.Width - 2.2\*Petal.Length - 2.6\*Petal.Width

Using the function **Plot()** produces plots of the linear discriminants, obtained by computing LD1 and LD2 for each of the training observations

```{r}
plot(model.lda)
```

```{r}
lda.data <- cbind(train.transformed, predict(model.lda)$x)

ggplot(lda.data, aes(LD1, LD2)) +
  geom_point(aes(color = Species))
```


> It can be seen that, our model correctly classified 100% of observations, which is excellent.

Note that, by default, the probability cutoff used to decide group-membership is 0.5 

In some situation, you might want to increase the precision of the model. In this case you can fine-tune the model by adjusting the posterior probability cutoff. For example, you can increase or lower the cutoff

#### Variable selection:

Note that, if the predictor variables are standardized before computing LDA, the discriminator weights can be used as measures of variable importance for feature selection

### Quardratic discriminant analysis - QDA

QDA is little bit more flexible than LDA, in the sense that it does not assumes the equality of variance/covariance. In other words, for QDA the covariance matrix can be different for each class.

LDA tends to be a better than QDA then you have a small training set.

In contrast, QDA is recommended if the training set is very large, so that the variance of the classifier is not a major issue, or if the assumption of a common covariance matrix for the K classes if clearly untenable

QDA can be computed using the R function qda() [MASS package]

```{r}
library(MASS)
#Fit the model
model.qda <- qda(Species~., data = train.transformed)
model.qda

# Make predictions
predictions.qda <- model.qda %>% predict(test.transformed)

# Model accuracy
mean(predictions.qda$class == test.transformed$Species)
```


## Mixture discriminant analysis

The LDA classifier assumes that each class comes from a single normal (or Gaussian ) distribution.

This is too restrictive.

For MDA, ther are classes, and each class is assumed to be a Gaussian mixture of subclasses, where each data point has a probability of belonging to each class. Equality of covariance matrix, among classes, is still assumed

```{r}
library(mda)
model.mda <- mda(Species~., data = train.transformed)
model.mda

# Make predictions

predicted.classes.mda <- model.mda %>% predict(test.transformed)

# Model accuracy
mean(predicted.classes.mda == test.transformed$Species)
```


### Flexible discriminant analysis - FDA 

FDA is a flexible extension of LDA that uses non-linear combinations of predictors such as splines. FDA is useful to model multivariate non-normality or non-linear relationships among variables within each group, alowing for a more accurate classification

```{r}
library(mda)
# Fit the model
model.fda <- fda(Species~., data = train.transformed)
model.fda

predicted.classes.fda <- model.fda %>% predict(test.transformed)
#Model accuracy
mean(predicted.classes.fda == test.transformed$Species)
```


### Regularized discriminant analysis

RDA builds a classification rule by regularizing the group covariance matrices allowing a more robust model against multicollinearity in the data. This might be very useful for a large multivariate data set containing highly correlated predictors.

Regularized discriminant analysis is a kind of a trade-off between LDA and QDA. Recall that, in LDA we assume equality of covariance matrix for all of the classes. QDA assumes different covariance matrices for all the classes. QDa assumes different covariance matrices for all the classes. Regularized discriminant analysis is an intermediate between LDA and QDA.

RDA shrinks the separte covariances of QDA toward a common covariance as in LDA. This improves the estimate of the covariance matrices in situations where the number of predictors is larger thant the number of samples in the training data, potentially leading to an improvement of the model accuracy.

```{r}
library(klaR)
# Fit the model
model.rda <- rda(Species~., data = train.transformed)

#  Make predictions
predictions.rda <- model.rda %>% predict(test.transformed)

# Model accuracy

mean(predictions.rda$class == test.transformed$Species)
```


## Naive Bayes Classifier

The **Naive Bayes Classifier** is a simple and powerful method that can be used for binary and multiclass classification problems.

Naive Bayes classifier predicts the class membership probability of observations using Bayes theorem, which is based on conditional probability, that is the probability of something to happen, given that something else has already occured.


Will use PimaIndiansDiabetes2 data set

#### Computing Naive Bayes

```{r}
library(klaR)
# Fit the model
model.naive <- NaiveBayes(diabetes ~., data = train.pima.indians)

model.naive

```

```{r}
# Make predictions
prediction.naive <- model.naive %>% predict(test.pima.indians)

# Model accuracy
mean(prediction.naive$class == test.pima.indians$diabetes)
```

#### Using caret R package

The caet R package can automatically train the model and assess the modle accuracy using k-fold cross-validation

```{r}
library(klaR)

set.seed(123)

model.naive2 <- train(diabetes~., data = train.pima.indians, method = "nb", trControl = trainControl("cv", number = 10))

# make predictions
predicted.classes.naive2 <- model.naive2 %>% predict(test.pima.indians)

# Model n accuracy

mean(predicted.classes.naive2 == test.pima.indians$diabetes)
```


### Support Vector Machine

**Support Vector Machine (or SVM)** is a machine learning technique used for classification tasks. Briefly, SVM works by identifying the optimal decision boundary that separates data points from different groups (or classes), and then predicts the class of new observations based on the separation boundary.

Depending on the situations, the different groups might be separable by a linear straight line or by a non-linear boundary line.

Support vector machine methods can handle both linear and non-linear class boundaries. It can be used for both two-classs and multi-class classification problems.

In real life data, the separation boundary is generally nonlinear. Technically, the SVM algorithm perform a non-linear classification using what is called the kernel trick. The most commonly used kernel transformations ar e_polynomial kernel_ and _radial kernel_

Note that, there is also an extension of the SVM for regression, called support vector regression.

#### Loading required R packages

```{r}
library(tidyverse)
library(caret)
```


#### Dataset

Data set: PimaIndiansDiabetes2 [in mlbench package]

```{r}
# Load the data
data("PimaIndiansDiabetes2", package = "mlbench")
pima.data.cleaned <- na.omit(PimaIndiansDiabetes2)

# Split the data into training and test set
set.seed(123)

t.sample <- pima.data.cleaned$diabetes %>% createDataPartition(p = 0.8, list = FALSE)
```

#### SVM linear classifier

In the following example variables are normalized to make their scale comparable. This is automatically done before building the SVM classifier by setting the option preProcess = c("center", "scale").

```{r}
# Fit the model on the training set
set.seed(123)

model.svm <- train(
  diabetes~., data = train.pima.indians, method = "svmLinear",
  trContro = trainControl("cv", number = 10),
  preProcess = c("center", "scale")
)

# Make predictions on the test data
predicted.classes.svm <- model.svm %>% predict(test.pima.indians)
head(predicted.classes.svm)
```

```{r}
# Computed model accuracy rate
mean(predicted.classes.svm == test.pima.indians$diabetes)
```

Note that, there is a tuning parameter C, also known as _Cost_, that determines the possible misclassifications. It essentially imposes a penalty to the model for making an error. The higher the value of C, the less likely it is that the SVM algorithm will misclassify a point.

By default **caret** builds the SVM linear classifier usin g C= 1. You can check this by typing model in R console

```{r}
model.svm
```

The following R code compute SVM for a grid values of C and choose automatically the final model for predictions:

```{r}
# Fit the model on the training set
set.seed(123)

model.svm2 <- train(
  diabetes ~., data = train.pima.indians, method = "svmLinear",
  trControl = trainControl("cv", number = 10),
  tuneGrid = expand.grid(C = seq(0.1, 2, length = 20)),
  preProcess = c("center", "scale")
)

# Plot model accuracy vs different values of Cost
plot(model.svm2)
```


```{r}
# Print the best tuning parameter C that maximizes model accuracy
model.svm2$bestTune
```


Let's use the best model 

```{r}
# Make predictions on the test data 
predicted.classess.svm2 <- model.svm2 %>% predict(test.pima.indians)

# Compute model accuracy rate
mean(predicted.classess.svm2 == test.pima.indians$diabetes)
```


### SVM classifier using Non-Linear Kernel

To build a non-linear SVM classifier, we can use either polynomial kernel or radial kernel function. 

* **Computing SVM using radial basis kernel**

```{r}
# Fit the model on the training set
set.seed(123)
model.svm.radial <- train(
  diabetes~., data = train.pima.indians, method = "svmRadial",
  trControl = trainControl("cv", number = 10),
  preProcess = c("center", "scale"),
  tuneLength = 10
)

# Print the best tuning parameter sigma and C that maximizes model accuracy

model.svm.radial$bestTune
```


```{r}
# Make predictions on the test data
predicted.classess.svm.radial <- model.svm.radial %>% predict(test.pima.indians)
# Compute model Accuracy rate
mean(predicted.classess.svm.radial == test.pima.indians$diabetes)
```

* **Computing SVM using polynomial basis kernel**:

```{r}
# Fit the model on the training set
set.seed(123)
model.svm.polynomial <- train(
  diabetes~., data = train.pima.indians, method = "svmPoly",
  trControl = trainControl("cv", number = 10),
  preProcess = c("center", "scale"),
  tuneLength = 4
)

# Print the best tuning parameter sigma and C that maximizes model accuracy

model.svm.polynomial$bestTune
```




```{r}
# Make predictions on the test data
predicted.classess.svm.polynomial <- model.svm.polynomial %>% predict(test.pima.indians)
# Compute model Accuracy rate
mean(predicted.classess.svm.polynomial == test.pima.indians$diabetes)
```


> In our examples, it can be seen that the SVM classifier using non-linear kernel gives a better result compared to the linear model.



## Classification Model Evaluation

After building a predictive classification model, you need to **evaluate the performance of the model**, that is how good the model is in predicting the outcome of new observations test data that have been not used to train the model.

The common use metrics and methods for assessing the performance of predictive classification models:

* **Average classification accuracy** - representing the proportion of correctly classified observations.

* **Confusion matrix** - which is 2x2 table showing four parameters, including the number of true positives, true negatives, false negatives and false positives.

* **Precision, Recall and Specificity** - which are three major performance metrics describing a predictive classification model

* **ROC curve** - which is a graphical summary of the overall performance of the model, showing the proportion of true positives and false positives at tall possible values of probability cutoff. The **Area Under the Curve(AUC)** summarizes the overall performance of the classifier.

#### Required R packages

* tidyverse for easy data manipulation and visualization
* caret for easy machine learning workflow

```{r}
library(tidyverse)
library(caret)
```

#### Building a classification model

To keep things simple we'll perform a binary classification, where the outcome variable can have only two possible values: negative vs positive.

We'll compute an example of linear discriminant analysis model using the **PimaIndiansDiabetes2** [mlbench package]

1. Split the data into training (80%, used to build the model) and test set (20%, used to evaluate the model performance):

```{r}
data("PimaIndiansDiabetes2", package = "mlbench")
pima.data.cleaned <- na.omit(PimaIndiansDiabetes2)
# Split the data into training and test set
set.seed(123)

t.sample <- pima.data.cleaned$diabetes %>% createDataPartition(p = 0.8, list = FALSE)

train.pima2 <- pima.data.cleaned[t.sample, ]
test.pima2 <- pima.data.cleaned[-t.sample, ]
```

2. Fit the LDA model on the training set and make preditions on the test data:

```{r}
library(MASS)
#Fit LDA

fit.lda <- lda(diabetes ~., data = train.pima2)

# Make predictions on the test data
predictions.pima2 <- predict(fit.lda, test.pima2)
preictions.probabilities2 <- predictions.pima2$posterior[,2]
predicted.classess2 <- predictions.pima2$class
observed.classes2 <- test.pima2$diabetes
```

#### Overall classification accuracy
The overall **classification accuracy** rate corresponds to the proportion of observations that have been correctly classified. Determining the raw classification accuracy is the first step in assessing the performance of a model.

```{r}
accuracy <- mean(observed.classes2 == predicted.classess2)
accuracy
```

```{r}
error <- mean(observed.classes2 != predicted.classess2)
error
```

> From the output avove, the linear discrimant analysis correctly predicted the individual outcome in 81% of the cases. This is by far better than random guessing. The misclassification error rate can be calculated as 100-81 = 19%

In our example, a binary classifier can make two types of errors:

* it can incorrectly assign an individual who is diabetes-positive to the diabetes-negative category
* it can incorrectly assign an individual who is diabetes-negative to the diabetes-positive category.

The proportion of these two types of errors can be determined by creating a **confution matrxi**, which compare the predicted coutcome values agains the known outcome vaues.

### Confusion matrix

The R function table() can be used to produce a **confusion matrix** in order to determin how many observations were correctly or incorrectly classified. It compares the observed and the predicted outcome values and shows the number of correct and incorrect predictions categorized by type of outcome.

```{r}
# Confusion matrix, number of cases
table(observed.classes2, predicted.classess2)
```


```{r}
# Confusion matrix, proportion of cases
table(observed.classes2, predicted.classess2) %>% prop.table() %>% round(digits = 3)
```

> The diagonal elements of the confusion matrix indicate correct predictions, while the off diagonals represent incorrect prediction. So, the correct classification rate is the sum of the number on the diagonal divided by the sample size in the test data. In our example, that is (48+15)/78 = 81%


* **True positives** (d): these are cases in which we predicted the individuals would be diabetes-positive and they were .
* **True negatives** (a): We predicted diabetes-negative, and the individuals were diabetes-negative
* **False positives** (b): We predicted diabetes-positive, but the individuals didn't actually hae diabetes. (Alsow known as a _Type I error._)
* **False negatives** (c): We predicted diabetes-negative, but they did have diabetes. (Also known as a _Type II error._)

>Technically the raw prediction accuracy of the model is defined as (TruePositives + TrueNegatives)/SampleSize.


### Precision, Recall and Specificity

In addition to the raw classification accuracy, there are many other metrics that are widely used to examine the performance of a classification model, including:

**Precision**, which is the proportion of true positives among all the individuals that have been predicted to be diabetes-positive by the model. This represents the accuracy of a predicted positive outcome. Precision = TruePositives/(TruePositives + FalsePOsitives)

**Sensitivity (or Recall)**, which is the **True Positive Rate** (TPR) or the proportion of identified positives among the diabetes-positive population (class = 1). Sensitivity = TruePOsitives/(TruePositives + FalseNegatives).

**Specificity**, which measures the **True Negative Rate** (TNR), that is the proportion of identified negatives among the diabetes-negative population (class = 0). Specificity = TrueNegatives/(TrueNegatives + FalseNegatives).

**False POsitive Rate** (FPR), which represents the proportion of identified positives among the healthy individuals (i.e. diabetes-negative). This can be seen as a false alarm. The FPR can be also calculated as 1-specificity. When positives are rare, the FPR can be high, leading to the situation where a predicted positive is most likely a negative.

```{r}
confusionMatrix(observed.classes2, predicted.classess2, positive = "pos")
```


> In our example, the sensitivity is ~58%, that is the proportion of diabetes-positive individuals that were correctly identified by the model as diabetes-positive.
The specificity of the model is ~92%, that is the proportion of diabetes-negative individuals that were correctly identified by the model as diabetes-negative.
The model precision or the proportion of positive predicted value is 79%.


### ROC curve

The **ROC curve (or receiver operating characteristics curve)** is apopular graphical measure for assessing the performance or the accuracy of a classifier, which corresponds to the total

### Computing and plotting ROC curve

The ROC analysis can be easily performed using the R package pROC

```{r}
library(pROC)
res.roc <- roc(observed.classes2,preictions.probabilities2)
plot.roc(res.roc, print.auc = TRUE)
```

```{r}
# Extract some interesting results
roc.data <- data_frame(
  thresholds = res.roc$thresholds,
  sensitivity = res.roc$sensitivities,
  specificity = res.roc$specificities
)

# Get the probability threshold for specificity = 0.6

roc.data %>% filter(specificity >= 0.6)
```




```{r}
plot.roc(res.roc, print.auc = TRUE, print.thres = "best")
```

```{r}
plot.roc(res.roc, print.thres = c(0.3,0.5,0.7))
```




