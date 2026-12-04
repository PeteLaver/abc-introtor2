
library(tidyverse)

library(NeuroDataSets)
data("pediatric_glioma_tbl_df")
df <- pediatric_glioma_tbl_df
str(df)
names(df)

# pre-specify the model

table(df$Died)
table(df$Pathology)
summary(df$Approx_Tumor_Vol)

hist(df$Approx_Tumor_Vol)

df2 <- df[which(df$Pathology=="GBM"),]
table(df2$Pathology)

boxplot(df2$Approx_Tumor_Vol~df2$Died)

library(beeswarm)

bp <- boxplot(df2$Approx_Tumor_Vol~df2$Died,plot=F)
medians <- bp$stats[3, ]
x_pos <- seq_along(bp$names)
boxplot(df2$Approx_Tumor_Vol~df2$Died, 
        log="y",
        at = c(1, 2) - 0.15, 
        boxwex = 0.1, 
        staplewex = 0,
        lty = 1,
        xlim = c(0.5, 2.5),
        axes=F,
        xlab="Survival endpoint",
        ylab="Tumour volume",
        col = c("steelblue", "coral")
        )
axis(2,col=NA,col.ticks = "black",las=2)
text(
  x = x_pos - 0.2,
  y = medians,
  labels = round(medians, 1),
  pos = 2,
  cex = 0.9,
  font = 1
)
text(
  x = x_pos,
  y = 3,
  labels = bp$names,
  xpd = T
)
beeswarm(df2$Approx_Tumor_Vol~df2$Died, 
         at = c(1, 2) + 0.15, 
         add = TRUE, 
         pch = 16, 
         col = c("steelblue", "coral")
         )



df2$log2_vol <- log2(df2$Approx_Tumor_Vol)
df2$Died2 <- as.integer(df2$Died=="Dead")
fit1 <- t.test(log(df2$Approx_Tumor_Vol) ~ Died2, data = df2)
exp(fit1$estimate[2]-fit1$estimate[1])
fit2 <- glm(Died2 ~ log2_vol, data = df2, family = binomial)
broom::tidy(fit2, exponentiate = TRUE, conf.int = TRUE)


