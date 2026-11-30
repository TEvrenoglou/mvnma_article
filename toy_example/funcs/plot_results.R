library(meta)
settings.meta(common = FALSE)
#
library(tidyverse)
library(ggplot2)
library(ggsci)


mods <- unique(res_all$mod)

out <- unique(res_all$outcome)

res_all$color <-
  as.character(factor(res_all$mod, levels = mods,
                      labels = c("blue", "chartreuse3", "black")))

res_all$treat <- factor(res_all$treat, levels = unique(res_all$treat))


#
#
# 1) Create graph for Early Response
#
#

dat1 <- res_all %>% filter(outcome == out[1], treat != "1")
#
mod1 <-
  metagen(est, se, subgroup = treat, studlab = mod, data = dat1, sm = "SMD")
#
filename1 <- paste0(subdir, "figures/TE_Outcome.1.tiff")
tiff(filename = filename1, width = 2000, height = 3000, res = 300)
forest(mod1,
       subgroup.name = "",
       header.line = TRUE,
       smlab = "",
       leftcols = "studlab",
       leftlabs = "Comparison\nTreatment vs Control",
       xlab = "Standardized Mean Difference",
       weight.study = "same",
       label.right = "Favors Control",
       label.left = "Favors Treatment",
       col.study = dat1$color,
       col.square = dat1$color,
       col.square.lines = dat1$color,
       addrow.overall = FALSE, hetstat = FALSE,
       overall = FALSE, subgroup = FALSE,
       subgroup.hetstat = FALSE, test.subgroup = FALSE)
dev.off()


#
#
# 2) Create graph for Outcome 2
#
#

dat2 <- res_all %>% filter(outcome == out[2], treat != "1")
#
mod2 <-
  metagen(est, se, subgroup = treat, studlab = mod, data = dat2, sm = "SMD")
#
filename2 <- paste0(subdir, "figures/TE_Outcome.2.tiff")
tiff(filename = filename2, width = 2000, height = 3000, res = 300)
forest(mod2,
       subgroup.name = "",
       header.line = TRUE,
       smlab = "",
       leftcols = "studlab",
       leftlabs = "Comparison\nTreatment vs Control",
       xlab = "Standardized Mean Difference",
       weight.study = "same",
       label.right = "Favors Control",
       label.left = "Favors Treatment",
       col.study = dat2$color,
       col.square = dat2$color,
       col.square.lines = dat2$color,
       addrow.overall = FALSE, hetstat = FALSE,
       overall = FALSE, subgroup = FALSE,
       subgroup.hetstat = FALSE, test.subgroup = FALSE)
dev.off()


#
#
# 3) Create graph for Outcome 3
#
#

dat3 <- res_all %>% filter(outcome == out[3], treat != "1")
#
mod3 <-
  metagen(est, se, subgroup = treat, studlab = mod, data = dat3, sm = "SMD")
#
filename3 <- paste0(subdir, "figures/TE_Outcome.3.tiff")
tiff(filename = filename3, width = 2000, height = 3000, res = 300)
forest(mod3,
       subgroup.name = "",
       header.line = TRUE,
       smlab = "",
       leftcols = "studlab",
       leftlabs = "Comparison\nTreatment vs Control",
       xlab = "Standardized Mean Difference",
       weight.study = "same",
       label.right = "Favors Control",
       label.left = "Favors Treatment",
       col.study = dat3$color,
       col.square = dat3$color,
       col.square.lines = dat3$color,
       addrow.overall = FALSE, hetstat = FALSE,
       overall = FALSE, subgroup = FALSE,
       subgroup.hetstat = FALSE, test.subgroup = FALSE)
dev.off()
