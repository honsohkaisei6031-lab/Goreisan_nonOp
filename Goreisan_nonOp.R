
Dataset <- readXL("C:/Users/sukwoo hong/OneDrive/Projects/Reviews/CSDH/nonOp/Goreisan_nonOp.xlsx", rownames=FALSE, header=TRUE, 
  na="", sheet="screen", stringsAsFactors=TRUE)

Dataset <- read_excel("C:/Users/sukwoo hong/OneDrive/Projects/Reviews/CSDH/nonOp/Goreisan_nonOp.xlsx", sheet="screen")

library(readxl)
library(meta)

# Forest plot of single-arm studies
single_arm_data <- data.frame(
  Study = c(
    "\u00233) Muramatsu et al., 2005",  # \u0023 is for "#"
    "\u00234) Miyagami & Kagawa, 2009",
    "\u00235) Asano et al., 2013",
    "\u00236) Fukushima et al., 2015",
    "\u00237) Mitsuhashi et al., 2015"
  ),
  Events = c(1, 0, 5, 18, 2),
  Total = c(11, 27, 29, 120, 11)
)

meta_single <- metaprop(
  event = Events,
  n = Total,
  studlab = Study,
  data = single_arm_data,
  sm = "PLOGIT",  #PFT is better for rare events espcially 0. 
  method = "Inverse",
  random = TRUE,
  fixed = FALSE,
  method.tau = "REML"
)

forest(
  meta_single,
  xlab = "Proportion (95% CI) requiring surgery",
  leftlabs = c("Study", "Events", "Total"),
  rightcols = c("effect", "ci"),
  print.tau2 = TRUE
)

#####Metaanalysis and metaregression for proportions#####
# Filter dataset once
TempDF <- Dataset[Dataset$exclude == 0 & Dataset$group_2 == 1, ]

# Keep only rows with complete data in these columns
TempDF <- TempDF[complete.cases(TempDF[, c("op_goreisan", "n_goreisan", "op_ctrl", "n_ctrl")]), ]

# Sort by author_year
TempDF <- TempDF[order(TempDF$author_year), ]

# Run meta-analysis
res <- metabin(op_goreisan, n_goreisan, op_ctrl, n_ctrl, data=TempDF,
               sm="OR", studlab=author_year,
               comb.fixed=TRUE, comb.random=TRUE)

print(res)

windows(width=7, height=7)
par(lwd=1, las=1, family="sans", cex=1, mgp=c(3.0,1,0))
forest.meta(res)