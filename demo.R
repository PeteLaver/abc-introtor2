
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
        ylab=expression("Tumor Volume (mm"^3*")"),      # provide a title for the y axis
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
         width = 9,                     # width inches
         height = 7                     # width inches
         )                              # end copy
dev.off()                               # save the plot to the file

# by how much do the two survival outcome groups differ?

str(df2$Died)                                        # look at the structure for the Died variable
df2$survival <- factor(df2$Died)                     # turn the string or text values into a factor with levels
str(df2$survival)                                    # look at the structure of the new variable

table(df2$Died)                                      # look at number of patients per survival outcome group 

aggregate(df2$Approx_Tumor_Vol,                      # get a summary or aggregate value for the volumes
          by=list(df2$Died),                         # grouped by the survival outcome group
          FUN=var                                    # and have that summary value be the variance
          )                                          # end the summary

# sample size and variance differ between the groups

fit1 <- t.test(                                      # run a t-test and save it to an object called fit1
  log(df2$Approx_Tumor_Vol) ~ survival,              # the model is the logarithms of the volumes by survival outcome group
  data = df2,                                        # the data set is our filtered glioblastoma data set
  alternative = "two.sided",                         # we didn't specify a priori which group we thought would have larger volumes
  var.equal = FALSE                                  # variances and sample sizes in the two groups differ, So Welch's test rather than Student's
)                                                    # end the t-test

fit1                                                 # look at the standard output from the t-test
fit1$estimate                                        # what are the group averages (on a log scale)
as.numeric(fit1$estimate[1]-fit1$estimate[2])        # what is the difference between groups (on a log scale)
fit1$conf.int                                        # what is the 95% confidence interval around that estimate
as.numeric(exp(fit1$estimate[1]-fit1$estimate[2]))   # what is the ratio of group 1 divided by group 2
as.numeric(exp(fit1$estimate[2]-fit1$estimate[1]))   # what is the ratio of group 2 divided by group 1

df2$log2_vol <- log2(df2$Approx_Tumor_Vol)

fit2 <- glm(
  survival ~ log2_vol, 
  data = df2, 
  family = binomial
)

broom::tidy(
  fit2, 
  exponentiate = TRUE, 
  conf.int = TRUE
)



