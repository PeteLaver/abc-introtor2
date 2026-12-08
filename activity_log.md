### [🏠 Main Readme](README.md) | [📋 Activity Log](activity_log.md)
---

### Type: Teaching

# NEXT STEPS

- pick up next session from the start of demo.R
- show how a paper can be rendered for different journal formats (preprint, review, etc.)
- cheatsheet for basic R syntax
  - https://rstudio.github.io/cheatsheets/base-r.pdf
  - https://cran.r-project.org/doc/contrib/Short-refcard.pdf
- check items missed from the activity log below 
  - e.g. help functions


# FLAGS

- None

# 2026-12-08

- Mock paper:
  - The content is in paper.qmd
  - styling is achieved by using a journal profile:
    - _quarto-elsevier-final.yml
    - _quarto-elsevier-review.yml
    - _quarto-plos-final.yml
    - _quarto-plos-review.yml
  - and coordinated via
    - _quarto.yml
  - in terminal, render the file as follows:
    - quarto render paper.qmd --to pdf # this just gives the standard quarto styling
    - quarto render paper.qmd --profile elsevier-review
    - quarto render paper.qmd --profile elsevier-final
    - quarto render paper.qmd --profile plos-review
    - quarto render paper.qmd --profiel plos-final
  - or create your own in-house style
    - quarto create extension journal
    - name it
    - move the folder created in the _extensions folder to the main _extensions folder of the project and the quarto-journals folder within that
    - move the template.qmd and the .bib to the main project folder
    - it can now be rendered directly
    - lots of work on the template files needed before it is usable

# 2026-12-03

- real-world analysis

library(tidyverse)
library(NeuroDataSets)
data("pediatric_glioma_tbl_df")
df <- pediatric_glioma_tbl_df
str(df)
names(df)

# prespecify the model

table(df$Died)
table(df$Pathology)
summary(df$Approx_Tumor_Vol)
df2 <- df[which(df$Pathology=="GBM"),]
table(df2$Pathology)
boxplot(df2$Approx_Tumor_Vol~df2$Died)
library(beeswarm)
boxplot(df2$Approx_Tumor_Vol~df2$Died, at = c(1, 2) - 0.15, boxwex = 0.25, col = "lightgray", xlim = c(0.5, 2.5), log="y")
beeswarm(df2$Approx_Tumor_Vol~df2$Died, at = c(1, 2) + 0.15, add = TRUE, pch = 16, col = c("steelblue", "coral"))

df2$log2_vol <- log2(df2$Approx_Tumor_Vol)
df2$Died2 <- as.integer(df2$Died=="Dead")
fit1 <- t.test(log(df2$Approx_Tumor_Vol) ~ Died2, data = df2)
exp(fit1$estimate[2]-fit1$estimate[1])
fit2 <- glm(Died2 ~ log2_vol, data = df2, family = binomial)
broom::tidy(fit2, exponentiate = TRUE, conf.int = TRUE)

# 2026-12-02

- Recap - what is R?
  - kitchen analogy
    - **kitchen basics**, stove/oven, sink, sharp knife: R [the things that do the work] - this is just a big collection of code
    - **kitchen counter** and drawers/cupboards: IDE [where you work, organise tools and ingredients, keep things tidy] - this is the interface between the user and the code
    - **recipe**: your code, saved as a script [written steps that anyone can follow]
    - **ingredients**: data [Excel, CSV, SPSS files]
    - **specialist gadgets**, egg boiler, air fryer: functions or packages [extend or add onto base R] - functions might be the specific gadget, let's say a bread knife. A package might be a collection of functions or gadgets. The example here would be a chef's knife roll. Bread knife, chef's knife, paring knife, filleting knife, and a honing steel.
    - **Yuppichef**, where you get the gadgets: CRAN, Bioconductor, GitHub. The difference is, you aren't actually paying for any of it. 
    - You then cook the meal
    - **final plating** to serve: Quarto to create a paper, slides, or a web page
    - **Recipe book** with dated, annotated edits: Git and GitHub

- Show base R
  - Just to know about it ... but you're unlikely to interface with the R software directly in the future
  - Just know that when you use R via another interface, this is running in the background

- Show RStudio
  - What is it?
    - Integrated development environment (user interface)
    - Multiple options, the three main ones are 
      - VSCode
      - RStudio
      - Positron
  - projects
    - **What is a project?**
      - it is just a folder on your laptop that contains a .Rproj file
      - You always open a project from within RStudio, or by double-clicking on the .Rproj folder
    - **Why work in projects?**
  - Why projects?
    - A folder that holds everything about an analysis
      - the analysis works the same wherever and whenever it is opened
      - portability and sharing
      - clean, separate sessions, with distinct working directories
      - natural unit for version control
      - natural unit for environment management (e.g. using renv)
      - organisation and habit
        - raw data goes untouched
    - One time: set global options
      - Tools ... Global options ... general
      - Uncheck "Restore .RData into workspace at startup"
      - Set "Save workspace to .RData on exit" to Never
    - For another time:
      my-project/
      ├── my-project.Rproj
      ├── data/          # raw data, never edited by hand
      ├── scripts/       # or just analysis.qmd
      └── output/        # figures, tables
      - renv
        install.packages("renv")
        renv::init()       # creates a project-local library and renv.lock
        renv::snapshot()   # record current package versions in renv.lock
        renv::restore()    # on another machine: install the recorded versions
        - After renv::init(), install.packages() installs into the project's own library (stored in a cache so copies aren't duplicated across projects), and the project's .Rprofile activates it automatically on opening. This is the renv.lock file from your demo repo.
  - File ... New Project ... New Directory ... New project ... 
  - give it a name and browse to where you want to store it
  - create project
  - **Three panes**
  - the basic unit of work is the R script
    - Files tab ... New file ... R script ... give it a name
  - **Four panes**
  - Difference between the console, terminal, and a script
  - type something into the console, hit enter
  - type something into the script, highlight and RUN or ctrl enter
  - calculations
- just-in-time syntax
  - function ... something()
  - small piece of specialised code
  - there are three types of functions:
    - **built-in functions** (come standard with R)
    - **package functions** (they are only available once we've installed and loaded package)
    - **user-defined functions** (custom functions that a user writes)  
- Getting help
  - help()
  - we've run this in the console
  - let's keep a record of this by saving it in a script
    - help() # general help documentation
    - help("help") # open the help page for a specific named function from a package that is loaded
    - ?mean # also opens the help page for a specific named function from a package that is loaded
    - ??mean # searches the help pages of all installed packages for the term (perhaps you don't know the name of the function you're looking for)
  - comments

- **objects and assignment**
- <- vs =
- **packages**
- install NeuroDataSets
- load library

# Install and load the NeuroDataSets package
install.packages("NeuroDataSets")
library(NeuroDataSets)

# Explore available datasets or documentation inside the package
help(package = "NeuroDataSets")

data(pediatric_glioma_tbl_df)
df <- pediatric_glioma_tbl_df

# 2026-12-01

- Repo created
