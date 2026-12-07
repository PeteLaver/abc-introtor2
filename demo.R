
# libraries ----

# install.packages("NeuroDataSets")
# install.packages("beeswarm")
# install.packages("broom")

library(NeuroDataSets)
library(beeswarm)
library(broom)

# data ----

data("pediatric_glioma_tbl_df")      # load into memory a demo dataset from NeuroDataSets
df <- pediatric_glioma_tbl_df        # create an object that holds that dataset
str(df)                              # display the structure of that object
names(df)                            # list the column headings (or field names) of that object

# pre-specify the model ----

# For a given brain tumour type, a child's 
# survival outcome (alive or deceased) may be
# associated with pre-resection tumour volume. 

# exploratory data analysis (EDA) ----

table(df$Died)                       # how many patients survived or died
table(df$Pathology)                  # how many patients had a given tumour type
summary(df$Approx_Tumor_Vol)         # summary statistics for the tumour volume
hist(df$Approx_Tumor_Vol)            # basic histogram

# what are two take-aways from the EDA on volumes?

# formal analysis ----

# boxplot of volume by survival outcome ----

df2 <- df[which(df$Pathology=="GBM"),]   # filter down to just the glioblastoma cases
table(df2$Pathology)                     # how many patients had a given tumour type

boxplot(df2$Approx_Tumor_Vol~df2$Died)   # basic boxplot of tumour volume by survival status

# let's try to create a better version of the standard boxplot

bp <- boxplot(df2$Approx_Tumor_Vol~df2$Died,plot=F)     # create a boxplot object, but don't plot it
medians <- bp$stats[3, ]                                # get the medians of the two groups
x_pos <- seq_along(bp$names)                            # get the position on the x axis of the two groups

par(mar=c(5,5,2,2))                                     # set the margins of the plotting area

boxplot(df2$Approx_Tumor_Vol~df2$Died,                  # the model that we're plotting (volume by survival status)
        log="y",                                        # use a log scale on the y axis because volumes appear to be lognormal
        at = c(1, 2) - 0.15,                            # we are shifting the boxes a little to the left to accommodate the beeswarm
        boxwex = 0.1,                                   # make the boxes narrower
        staplewex = 0,                                  # remove the lines on the whiskers
        lty = 1,                                        # set the type of line, 1 = solid
        xlim = c(0.5, 2.5),                             # set the limits of the x axis
        axes=FALSE,                                     # don't plot the default axes now
        xlab="Survival endpoint",                       # provide a title for the x axis
        ylab="Tumor Volume (log scale)",                # provide a title for the y axis
        col = c("steelblue", "coral")                   # give the boxes colours
        )                                               # end the boxplot command

# plot the y axis
axis(2,                                 # plot the y axis,   
     col=NA,                            # without the line,
     col.ticks = "black",               # with tick marks,
     las=2                              # and rotate the labels
     )                                  # end the axis command

# label the medians
text(                                   # start a text annotation
  x = x_pos - 0.2,                      # use the x axis positions that we determined earlier, with a leftward shift
  y = medians,                          # use the medians as the y axis heights
  labels = round(medians, 1),           # for annotation labels, use the median values, but round them to 1 decimal place
  pos = 2                               # position the label to the left of the point
)                                       # end this text annotation

# print survival group names
text(                                   # start a text annotation
  x = x_pos,                            # use the x axis positions that we determined earlier, no shift
  y = 3,                                # how high on the y axis for the names, trial and error with log = y
  labels = bp$names,                    # get the group names from our boxplot object
  xpd = TRUE                            # allow the text to be printed in the margins of the plot
)                                       # end this text annotation

beeswarm(df2$Approx_Tumor_Vol~df2$Died, # plot beeswarm points for volume by survival group
         at = c(1, 2) + 0.15,           # shift the points to the right for each group
         add = TRUE,                    # add the points to the current plot instead of creating a new plot
         pch = 16,                      # for point symbol, use a dot with a coloured fill
         col = c("steelblue", "coral")  # use these colours for the two groups
         )                              # end the beeswarm plotting

dev.copy(png,                           # copy what you have in the plot area into a PNG object (or PDF, SVG, TIFF, etc)
         filename = "boxplot.png",      # file name
         width = 672,                   # width in pixels (PDF would be in inches)
         height = 480,                  # width in pixels (PDF would be in inches)
         res = 96                       # resolution (dpi), not applicable for PDF
         )                              # end copy
dev.off()                               # save the plot to the file

dev.copy(pdf,                           # copy what you have in the plot area into a PDF object
         file = "boxplot.pdf",          # file name
         width = 7,                     # width inches
         height = 5                     # width inches
         )                              # end copy
dev.off()                               # save the plot to the file

# create a function to store the plot

plot_groups <- function(data){
  par(mar=c(5,5,2,2))
  
  boxplot(data$Approx_Tumor_Vol~data$Died,
          log="y",
          at = c(1, 2) - 0.15,
          boxwex = 0.1,
          staplewex = 0,
          lty = 1,
          xlim = c(0.5, 2.5),
          axes=FALSE,
          xlab="Survival endpoint",
          ylab="Tumor Volume (log scale)",
          col = c("steelblue", "coral")
  )
  
  # plot the y axis
  axis(2,
       col=NA,
       col.ticks = "black",
       las=2
  )
  
  # label the medians
  text(
    x = x_pos - 0.2,
    y = medians,
    labels = round(medians, 1),
    pos = 2
  )
  
  # print survival group names
  text(
    x = x_pos,
    y = 3,
    labels = bp$names,
    xpd = TRUE
  )
  
  beeswarm(data$Approx_Tumor_Vol~data$Died,
           at = c(1, 2) + 0.15,
           add = TRUE,
           pch = 16,
           col = c("steelblue", "coral")
  )
}

plot_groups(df2)

# effect size ----

# by how much do the two survival outcome groups differ?

str(df2$Died)                                        # look at the structure for the Died variable
df2$died <- factor(df2$Died)                         # turn the string or text values into a factor with levels
str(df2$died)                                        # look at the structure of the new variable

table(df2$died)                                      # look at number of patients per survival outcome group 

aggregate(df2$Approx_Tumor_Vol,                      # get a summary or aggregate value for the volumes
          by=list(df2$Died),                         # grouped by the survival outcome group
          FUN=var                                    # and have that summary value be the variance
          )                                          # end the summary

# sample size and variance differ between the groups

fit1 <- t.test(                                      # run a t-test and save it to an object called fit1
  log(df2$Approx_Tumor_Vol) ~ died,                  # the model is the logarithms of the volumes by survival outcome group
  data = df2,                                        # the data set is our filtered glioblastoma data set
  alternative = "two.sided",                         # we didn't specify a priori which group we thought would have larger volumes
  var.equal = FALSE                                  # variances and sample sizes in the two groups differ, So Welch's test rather than Student's
)                                                    # end the t-test

fit1                                                 # look at the standard output from the t-test
fit1$estimate                                        # what are the group averages (on a log scale)
as.numeric(fit1$estimate[1]-fit1$estimate[2])        # what is the difference between groups (on a log scale)
fit1$conf.int                                        # what is the 95% confidence interval around that estimate
as.numeric(exp(fit1$estimate[1]-fit1$estimate[2]))   # what is the ratio of group 1 divided by group 2, exponentiated
as.numeric(exp(fit1$estimate[2]-fit1$estimate[1]))   # what is the ratio of group 2 divided by group 1, exponentiated

as.numeric(exp(fit1$conf.int))                       # what is the exponentiated confidence interval around the ratio of group 1 over group 2

# the confidence interval isn't the one we want
# the fix is to swap the order of the categories

# factor for the t-test 
df2$outcome <- factor(
  df2$Died,                          # turn the original data from text strings to factors
  levels = c("Dead", "Alive")        # make Dead the first in the list 
)
df2$outcome                          # note which group 1 and which is group 2



fit1 <- t.test(                                      # run a t-test and save it to an object called fit1
  log(df2$Approx_Tumor_Vol) ~ outcome,               # the model is the logarithms of the volumes by survival outcome group
  data = df2,                                        # the data set is our filtered glioblastoma data set
  alternative = "two.sided",                         # we didn't specify a priori which group we thought would have larger volumes
  var.equal = FALSE                                  # variances and sample sizes in the two groups differ, So Welch's test rather than Student's
)                                                    # end the t-test

fit1                                                 # look at the standard output from the t-test
fit1$estimate                                        # what are the group averages (on a log scale)
as.numeric(fit1$estimate[1]-fit1$estimate[2])        # what is the difference between groups (on a log scale)
fit1$conf.int                                        # what is the 95% confidence interval around that estimate
as.numeric(exp(fit1$estimate[1]-fit1$estimate[2]))   # what is the ratio of group 1 divided by group 2, exponentiated
as.numeric(exp(fit1$estimate[2]-fit1$estimate[1]))   # what is the ratio of group 2 divided by group 1, exponentiated

as.numeric(exp(fit1$conf.int))                       # what is the exponentiated confidence interval around the ratio of group 1 over group 2

ratio_dead_over_alive <- as.numeric(                 # create an object to store the ratio that we want
  exp(fit1$estimate[1]-fit1$estimate[2])
)
ratio_lci <- as.numeric(exp(fit1$conf.int))[1]       # create an object for the lower 95% confidence interval
ratio_uci <- as.numeric(exp(fit1$conf.int))[2]       # create an object for the upper 95% confidence interval

# logistic model (odds of death) ----

df2$log2_vol <- log2(df2$Approx_Tumor_Vol)           # log transform the volume (log2 is a doubling scale)
df2$died01 <- as.integer(df2$Died == "Dead")         # for plotting a logistic model we need 1s and 0s for the response

fit2 <- glm(                                         # glm: generalised linear model
  died ~ log2_vol,                                   # model the alive/dead response as a function of log-transformed volume
  data = df2,                                        # the data set we are using
  family = binomial                                  # the type of model: binomial for logistic regression
)

fit2                                                 # look at the output of the model

res <- data.frame(                                   # create a data frame
  term      = names(coef(fit2)),                     # first column is called "term" and is the model coefficient names
  estimate  = exp(coef(fit2)),                       # exponentiate the model coefficients
  std.error = coef(summary(fit2))[, "Std. Error"],   # leave standard errors as is
  statistic = coef(summary(fit2))[, "z value"],      # leave Z scores as is
  p.value   = coef(summary(fit2))[, "Pr(>|z|)"],     # leave p values as is
  conf.low  = exp(confint(fit2)[, 1]),               # exponentiate the confidence interval
  conf.high = exp(confint(fit2)[, 2]),               # exponentiate the confidence interval
  row.names = NULL                                   # remove row names
)
res                                                  # look at the model output

glm_estimate <- res$estimate[2]                      # save the model estimate as an object
glm_lci <- res$conf.low[2]                           # save the lower confidence bound 
glm_uci <- res$conf.high[2]                          # save the upper confidence bound

# without adjusting for other factors, a doubling of tumour volume
# is associated with glm_estimate times the odds of death
# (95% CI, glm_lci to glm_uci).

hist(df2$Approx_Tumor_Vol)                           # check the distribution of volumes again

newdat <- data.frame(                                # create a new data frame
  Approx_Tumor_Vol = c(250, 1000, 2000)              # we're picking values from lower end, middle, and upper end of the distribution
)   
newdat$log2_vol <- log2(newdat$Approx_Tumor_Vol)     # log2 transform the values
newdat$p_death <- predict(                           # now, we're going to predict new probability of death values
  fit2,                                              # use the logistic model fit
  newdata = newdat,                                  # supply the new data points that we've just chosen
  type = "response"                                  # get predicted probability instead of log odds (the former is a choice for point estimates)
)
newdat                                               # look at the predictions

grid <- data.frame(                                  # do the same, but for many more values
  log2_vol = seq(                                    # let's generate a sequence of input values
    min(df2$log2_vol),                               # start at the minimum log2 volume in the data
    max(df2$log2_vol),                               # end at the maximum log2 volume in the data
    length.out = 200                                 # give me 200 values spaced evenly between those points
  )
)
pr <- predict(                                       # create a new prediction object
  fit2,                                              # use the same logisitc model
  newdata = grid,                                    # supply the new 200 values
  type = "link",                                     # this time, give me the log-odds prediction (the choice for graphing curves)
  se.fit = TRUE                                      
)
grid$fit   <- plogis(pr$fit)                         # now we'll get the probability of death instead of log odds
grid$lower <- plogis(pr$fit - 1.96 * pr$se.fit)      # and we do the same for the confidence bound
grid$upper <- plogis(pr$fit + 1.96 * pr$se.fit)

ticks <- seq(                                        # we want to get tick marks using a sequence
  floor(min(df2$log2_vol)),                          # from the smallest log2 volume
  ceiling(max(df2$log2_vol)),                        # to the largest log2 volume
  by = 1                                             # in intervals of 1 (or doublings on the log2 scale)
)

set.seed(1)                                          # fix the randomization so that you get the same set of random numbers
plot(df2$log2_vol, df2$died01 + runif(               # jitter so points don't overlap using random uniform distribution
  nrow(df2),                                         # each index or row gets a jitter
  -0.03,                                             # the lower bound of the uniform distribution
  0.03                                               # the upper bound of the uniform distribution
),   
     xlab = "Approx. tumour volume (log2 scale)",    # give the x axis a title
     ylab = "Probability of death",                  # give the y axis a title
     ylim = c(-0.05, 1.05),                          # set limits to the y axis to account for jittering
     pch = 16,                                       # choose the type of point (filled dot)
     col = adjustcolor("grey10", 0.5),               # set the dot colour
     axes = F)                                       # don't display the default axes
axis(                                                # now add a custom axis
  1,                                                 # for the x axis (1)
  at = ticks,                                        # put ticks at our custom tick values
  labels = 2^ticks,                                  # but label the ticks on the raw (not log2) scale
  col = NA,                                          # suppress the axis line
  col.ticks = "black"                                # make the tick marks black
)
axis(2, col = NA, col.ticks = "black", las = 2)      # create a custom y axis

polygon(                                             # create a polygon for the 95% CI
  c(grid$log2_vol, rev(grid$log2_vol)),              # x values from our grid object that now has predictions
  c(grid$lower, rev(grid$upper)),                    # y values from our grid object
  col = adjustcolor("#c45426", 0.2),                 # set the colour with transparency
  border = NA                                        # no border
) 
lines(                                               # add a line for the model fit
  grid$log2_vol,                                     # x values
  grid$fit,                                          # y values
  lwd = 3,                                           # line width
  col = "#c45426"                                    # line colour
)
rug(df2$log2_vol,col = "blue")                       # add a rug plot (density representation) to the bottom of the plot
abline(h = mean(df2$died01), lty = 2)                # add a horizontal line at the naive probability of death

# create a function to store the plot as an object

plot_model <- function(data1,data2){
  set.seed(1)
  plot(data1$log2_vol, data1$died01 + runif(
    nrow(data1),
    -0.03,
    0.03
  ),   
  xlab = "Approx. tumour volume (log2 scale)",
  ylab = "Probability of death",
  ylim = c(-0.05, 1.05),
  pch = 16,
  col = adjustcolor("grey10", 0.5),
  axes = F)
  axis(
    1,
    at = ticks,
    labels = 2^ticks,
    col = NA,
    col.ticks = "black"
  )
  axis(2, col = NA, col.ticks = "black", las = 2)
  
  polygon(
    c(data2$log2_vol, rev(data2$log2_vol)),
    c(data2$lower, rev(data2$upper)),
    col = adjustcolor("#c45426", 0.2),
    border = NA
  ) 
  lines(
    data2$log2_vol,
    data2$fit,
    lwd = 3,
    col = "#c45426"
  )
  rug(data1$log2_vol,col = "blue")
  abline(h = mean(data1$died01), lty = 2)
}

plot_model(df2,grid)


# quarto code ----

---
  title: "Association between tumour volume and survival endpoint in glioblastoma"
subtitle: "A cursory or toy demo analysis"
author: "Pete Laver"
date: today

format:
  pdf: default
elsevier-pdf:
  # plos-pdf:
  keep-tex: true
---
  
```{r}
#| label: analysis-from-script
#| include: false


```

In this data set (n = `r nrow(df2)` patients), and without adjusting for other factors, we found that patients with glioblastoma who died (n = `r sum(df2$died01)`) had a pre-resection tumour volume that was on average `r round(ratio_dead_over_alive,2)` times as large (95% CI, `r round(ratio_lci,2)` to `r round(ratio_uci,2)`) as that of patients who survived (@fig-groups).

```{r}
#| label: fig-groups
#| fig-cap: "Glioblastoma tumour volume by survival endpoint."
#| fig-width: 7
#| fig-height: 5
#| echo: false

plot_groups(df2)
```

Using logistic regression on the same data, again without adjusting for other potential factors, each doubling of glioblastoma tumour volume was associated with `r round(glm_estimate,2)` times the odds of death (95% CI, `r round(glm_lci,2)` to `r round(glm_uci,2)`) (@fig-model). 

```{r}
#| label: fig-model
#| fig-cap: "Association between odds of death and glioblastoma tumour volume."
#| fig-width: 7
#| fig-height: 5
#| echo: false

plot_model(df2, grid)
```












