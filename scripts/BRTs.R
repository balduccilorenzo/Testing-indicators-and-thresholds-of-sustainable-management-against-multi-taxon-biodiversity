# Call library ----
library(tidyverse)
library(gbm)
library(dismo)
library(cowplot)
library(readxl)
library(svglite)

# Call data ----
dataLI <- read_xlsx("data/dataLI.xlsx") #Lichens
dataVP <- read_xlsx("data/dataVP.xlsx") #Vascular Plants (diagnostic species of the understorey, < 1 m)
dataDA <- read_xlsx("data/dataDA.xlsx") #Deadwood Arthropods
dataUA <- read_xlsx("data/dataUA.xlsx") #Understory Arthropods

# Data formatting ----
dataLI <- as.data.frame(dataLI)
dataVP <- as.data.frame(dataVP)
dataDA <- as.data.frame(dataDA)
dataUA <- as.data.frame(dataUA)

dataVP$PCD <- dataVP$PCD / 100   # cover from 0 to 1

dataLI$siteID <- as.ordered(dataLI$siteID)
dataVP$siteID <- as.ordered(dataVP$siteID)
dataDA$siteID <- as.ordered(dataDA$siteID)
dataUA$siteID <- as.ordered(dataUA$siteID)

dataLI$habitat <- as.factor(dataLI$habitat)
dataVP$habitat <- as.factor(dataVP$habitat)
dataDA$habitat <- as.factor(dataDA$habitat)
dataUA$habitat <- as.factor(dataUA$habitat)

# folders for the outputs
dir.create("results/models", recursive = TRUE, showWarnings = FALSE)
dir.create("plots/Figures", recursive = TRUE, showWarnings = FALSE)
dir.create("plots/Appendix_S1", recursive = TRUE, showWarnings = FALSE)

## 1. BRTs ----

# predictors (variabili esplicative), same for all the response variables of each group
# TBA = total basal area, QMD = quadratic mean diameter, GINI = Gini coefficient of the diameters
x.plants <- c("siteID", "CC", "IBP_TOT", "Trems_N_type", "Trems_Sum", "TBA", "QMD", "GINI",
              "tree_richness_raw", "habitat")   # vascular plants and lichens
x.DA     <- c("diam", "decay_class", "IBP_TOT", "Trems_N_type", "Trems_Sum", "siteID",
              "tree_richness_raw", "habitat")   # deadwood arthropods
x.UA     <- c("TBA", "QMD", "GINI", "IBP_TOT", "Trems_N_type", "Trems_Sum", "CC", "SC", "HC", "siteID",
              "tree_richness_raw", "habitat")   # understory arthropods

# settings to test
# tree complexity or number of nodes: less complex trees bring to a greater number of produced trees
# learning rate: the contribution of each tree, low learning rates bring to a greater number of produced trees
# bag fraction: portion of data to select each time to build the trees
# (0.5 means that at each interaction, 50% of the data is randomly selected)
settings <- list(c(tc = 2, lr = 0.0025, bf = 0.75),   # 1. tree.complexity = 2, bag.fraction = 0.75
                 c(tc = 3, lr = 0.001,  bf = 0.75),   # 2. tree.complexity = 3, bag.fraction = 0.75
                 c(tc = 5, lr = 0.0025, bf = 0.75),   # 3. tree.complexity = 5, bag.fraction = 0.75
                 c(tc = 2, lr = 0.0025, bf = 0.5),    # 4. tree.complexity = 2, bag.fraction = 0.5
                 c(tc = 3, lr = 0.0025, bf = 0.5))    # 5. tree.complexity = 3, bag.fraction = 0.5

# each model is repeated with 5 seeds
seeds <- c(123, 45, 77, 200, 999)

# function for one seed: fit the 5 settings and take the best (highest correlation mean)
# lr.scale is used to decrease the learning rate if there are too few trees
br.seed <- function(data, y, x, family, seed, lr.scale = 1) {

  # for richness and Shannon of vascular plants GINI, Trems_Sum and QMD are monotone
  # (positive or negative as the spearman correlation with the response)
  mono <- rep(0, length(x))
  if (y %in% c("richness_diag", "shannon_diag")) {
    for (v in intersect(c("GINI", "Trems_Sum", "QMD"), x)) {
      mono[x == v] <- sign(cor(data[[v]], data[[y]], method = "spearman", use = "complete.obs"))
    }
  }

  models <- list()
  for (i in 1:length(settings)) {
    set.seed(seed)
    models[i] <- list(tryCatch(gbm.step(data = data,
                                     gbm.x = match(x, names(data)),   # predictors
                                     gbm.y = match(y, names(data)),   # response variable
                                     family = family,                 # distribution
                                     tree.complexity = settings[[i]][["tc"]],
                                     learning.rate = settings[[i]][["lr"]] * lr.scale,
                                     bag.fraction = settings[[i]][["bf"]],
                                     var.monotone = mono,
                                     plot.main = FALSE, silent = TRUE, verbose = FALSE),
                            error = function(e) NULL))   # if the model does not converge
  }

  # model comparisons (best is highest correlation mean)
  res.cv.corr <- c()
  for (i in 1:length(models)) {
    if (is.null(models[[i]])) {
      res.cv.corr[i] <- NA
    } else {
      res.cv.corr[i] <- models[[i]]$cv.statistics$correlation.mean
    }
  }
  if (all(is.na(res.cv.corr))) return(NULL)
  models[[which.max(res.cv.corr)]]
}

# function for the 5 seeds: the final model is the best (highest correlation mean) with at least 1000 trees
# (Elith et al. 2008) and less than 10000 trees
# if there is no model with 1000 trees, it is done again with learning rate / 5
# the models are saved in results/models, if they are already there they are not fitted again
br.best <- function(data, y, x, family, name) {

  f <- paste0("results/models/", name, ".rds")
  if (file.exists(f)) return(readRDS(f))

  for (lr.scale in c(1, 0.2)) {
    runs <- list()
    for (s in seeds) {
      runs[[as.character(s)]] <- br.seed(data, y, x, family, s, lr.scale)
    }
    runs <- runs[!sapply(runs, is.null)]

    # table with the 5 seeds
    tab <- data.frame()
    for (s in names(runs)) {
      m <- runs[[s]]
      tab <- rbind(tab, data.frame(seed = as.integer(s),
                                   tree.complexity = m$gbm.call$tree.complexity,
                                   learning.rate = m$gbm.call$learning.rate,
                                   bag.fraction = m$gbm.call$bag.fraction,
                                   n.trees = m$n.trees,
                                   cv.corr = m$cv.statistics$correlation.mean))
    }
    if (any(tab$n.trees >= 1000)) break
  }

  # best seed
  ok <- tab$n.trees >= 1000 & tab$n.trees < 10000
  if (any(ok)) {
    pool <- tab[ok, ]
  } else if (any(tab$n.trees < 10000)) {
    pool <- tab[tab$n.trees < 10000, ]
  } else {
    pool <- tab
  }
  best <- pool$seed[which.max(pool$cv.corr)]

  res <- list(model = runs[[as.character(best)]], runs = tab, seed = best)
  saveRDS(res, f)
  res
}

### 1.1 Lichens ----

# richness
br.LI.rich <- br.best(dataLI, "richness", x.plants, "poisson", "LI_rich")
br.LI.rich$runs   # 5 seeds

# Shannon
br.LI.shan <- br.best(dataLI, "shannon", x.plants, "gaussian", "LI_shan")
br.LI.shan$runs


### 1.2 Vascular Plants ----

# cover of diagnostic species
br.VP.cover <- br.best(dataVP, "PCD", x.plants, "gaussian", "VP_cover")
br.VP.cover$runs

# richness of diagnostic species
br.VP.rich <- br.best(dataVP, "richness_diag", x.plants, "poisson", "VP_rich")
br.VP.rich$runs

# Shannon of diagnostic species
br.VP.shan <- br.best(dataVP, "shannon_diag", x.plants, "gaussian", "VP_shan")
br.VP.shan$runs


### 1.3 Deadwood Arthropods ----

# richness
br.DA.rich <- br.best(dataDA, "richness", x.DA, "poisson", "DA_rich")
br.DA.rich$runs

# Shannon
br.DA.shan <- br.best(dataDA, "shannon", x.DA, "gaussian", "DA_shan")
br.DA.shan$runs


### 1.4 Understory Arthropods ----

# richness
br.UA.rich <- br.best(dataUA, "richness", x.UA, "poisson", "UA_rich")
br.UA.rich$runs

# Shannon
br.UA.shan <- br.best(dataUA, "shannon", x.UA, "gaussian", "UA_shan")
br.UA.shan$runs


### 1.5 Model properties (Table S5) ----

# all the models together
M <- list(VP_cover = br.VP.cover$model, VP_rich = br.VP.rich$model, VP_shan = br.VP.shan$model,
          LI_rich = br.LI.rich$model, LI_shan = br.LI.shan$model,
          DA_rich = br.DA.rich$model, DA_shan = br.DA.shan$model,
          UA_rich = br.UA.rich$model, UA_shan = br.UA.shan$model)
runs <- list(VP_cover = br.VP.cover$runs, VP_rich = br.VP.rich$runs, VP_shan = br.VP.shan$runs,
             LI_rich = br.LI.rich$runs, LI_shan = br.LI.shan$runs,
             DA_rich = br.DA.rich$runs, DA_shan = br.DA.shan$runs,
             UA_rich = br.UA.rich$runs, UA_shan = br.UA.shan$runs)

model.names <- c(VP_cover = "Vascular plants - cover of diagnostic species",
                 VP_rich  = "Vascular plants - richness of diagnostic species",
                 VP_shan  = "Vascular plants - Shannon of diagnostic species",
                 LI_rich  = "Epiphytic lichens - richness",
                 LI_shan  = "Epiphytic lichens - Shannon",
                 DA_rich  = "Deadwood arthropods - richness",
                 DA_shan  = "Deadwood arthropods - Shannon",
                 UA_rich  = "Understorey arthropods - richness",
                 UA_shan  = "Understorey arthropods - Shannon")

#model properties
TableS5 <- data.frame()
for (k in names(M)) {
  m <- M[[k]]
  TableS5 <- rbind(TableS5, data.frame(model = model.names[[k]],
                                       n = nrow(m$gbm.call$dataframe),
                                       family = m$gbm.call$family,
                                       tree.complexity = m$gbm.call$tree.complexity,
                                       learning.rate = m$gbm.call$learning.rate,
                                       bag.fraction = m$gbm.call$bag.fraction,
                                       n.trees = m$n.trees,
                                       D2 = round(1-(m$self.statistics$mean.resid/m$self.statistics$mean.null), 3),   # explained deviance
                                       CV = round(m$cv.statistics$correlation.mean, 3),
                                       CV_se = round(m$cv.statistics$correlation.se, 3),
                                       CV_min_5runs = round(min(runs[[k]]$cv.corr), 3),   # min and max of the 5 seeds
                                       CV_max_5runs = round(max(runs[[k]]$cv.corr), 3),
                                       SS = round(m$self.statistics$correlation, 3),   # SS correlation
                                       D2_cv = round((m$self.statistics$mean.null - m$cv.statistics$deviance.mean) /
                                                       m$self.statistics$mean.null, 3)))   # explained deviance cv
}
TableS5
write.csv(TableS5, "results/Table_S5_final_models.csv", row.names = FALSE)

# all the seeds
runs.all <- data.frame()
for (k in names(runs)) {
  runs.all <- rbind(runs.all, data.frame(model = model.names[[k]], runs[[k]]))
}
write.csv(runs.all, "results/BRT_runs_per_seed.csv", row.names = FALSE)


## 2. Plots ----

#Change names of the variables
var.labels <- c(siteID = "Site", habitat = "Habitat", tree_richness_raw = "Tree Species Richness",
                CC = "Canopy Cover", SC = "Shrub Cover", HC = "Herb Cover",
                Trems_Sum = "TreMs Abundance", Trems_N_type = "TreMs Diversity", IBP_TOT = "IBP",
                diam = "Diameter", decay_class = "Decay Class",
                TBA = "Total Basal Area", QMD = "Quadratic Mean Diameter", GINI = "Gini Coefficient")
habitat.short <- c("Castanea sativa" = "C. sativa", "Quercus ilex" = "Q. ilex", "Pinus nigra" = "P. nigra", "Quercus suber" = "Q. suber")

# Custom colors for the 4 taxonomic groups
col.line <- c(VP = "#43A047", LI = "#56B4E9", DA = "#F44336", UA = "#AB47BC")
color_palettes <- list(VP = c("#1B5E20", "#4CAF50", "#A5D6A7"),
                       LI = c("#0D47A1", "#64B5F6"),
                       DA = c("#B71C1C", "#EF9A9A"),
                       UA = c("#6A1B9A", "#CE93D8"))

# save png and svg
save.plot <- function(p, file, w, h, dpi = 500) {
  ggsave(paste0(file, ".png"), p, width = w, height = h, dpi = dpi, bg = "white")
  ggsave(paste0(file, ".svg"), p, width = w, height = h, device = svglite::svglite, bg = "white")
}

### 2.1 Relative influence of all the models (Figure 3) ----

# order of the variables (as Table 1)
var.order <- c("siteID", "habitat", "tree_richness_raw", "IBP_TOT", "Trems_Sum", "Trems_N_type", "CC", "TBA", "QMD", "GINI",
               "decay_class", "diam", "SC", "HC")
row.labels.fig <- c(siteID = "Site", habitat = "Habitat type", tree_richness_raw = "Tree species richness", CC = "Canopy cover",
                    IBP_TOT = "IBP", Trems_Sum = "TreMs abundance", Trems_N_type = "TreMs diversity",
                    TBA = "Total basal area", QMD = "Quadratic mean diameter", GINI = "Gini coefficient of diameters",
                    decay_class = "Decay class", diam = "Diameter",
                    SC = "Shrub cover", HC = "Herb cover")

# Create dataframe: relative influence of each variable (rows) in each model (columns), NA if the variable is not in the model
rel.inf.matrix <- matrix(NA, nrow = length(var.order), ncol = length(M), dimnames = list(var.order, names(M)))
for (k in names(M)) {
  r <- summary(M[[k]], plotit = FALSE)
  rel.inf.matrix[, k] <- setNames(r$rel.inf, as.character(r$var))[var.order]
}

# model properties for the bottom of the figure
n.pred  <- sapply(M, function(m) length(m$gbm.call$predictor.names))
n.trees <- sapply(M, function(m) m$n.trees)
d2.tr   <- sapply(M, function(m) 1 - m$self.statistics$mean.resid / m$self.statistics$mean.null)   # explained deviance
d2.cv   <- sapply(M, function(m) (m$self.statistics$mean.null - m$cv.statistics$deviance.mean) / m$self.statistics$mean.null)
cv.corr <- sapply(M, function(m) m$cv.statistics$correlation.mean)
ss.corr <- sapply(M, function(m) m$self.statistics$correlation)   # SS correlation

# lighter color (a = 0 white, a = 1 full color)
tint <- function(col, a) {
  out <- c()
  for (i in 1:length(col)) {
    k <- col2rgb(col[i])[, 1]
    out[i] <- rgb(255 - (255 - k[1]) * a[i], 255 - (255 - k[2]) * a[i], 255 - (255 - k[3]) * a[i], maxColorValue = 255)
  }
  out
}
model.col <- c(rep(col.line[["VP"]], 3), rep(col.line[["LI"]], 2), rep(col.line[["DA"]], 2), rep(col.line[["UA"]], 2))

# position of the boxes (1 = width of one column)
x0 <- 3.6                   # space for the names of the variables
h <- 0.62                   # height of one row
hg <- 1.7 * h               # height of the names of the groups
hs <- 1.9 * h               # height of the names of the response variables
y.top <- -(hg + hs + 0.06)
row.y <- function(i) y.top - (i - 0.5) * h
y.min <- y.top - (length(var.order) + 6) * h - 0.1

# names of the groups
groups <- data.frame(xmin = x0 + c(0, 3, 5, 7),
                     xmax = x0 + c(3, 5, 7, 9),
                     label = c("Vascular\nplants", "Epiphytic\nlichens", "Deadwood\narthropods", "Understorey\narthropods"),
                     fill = unname(col.line))
# names of the response variables
responses <- data.frame(xmin = x0 + 0:8,
                        xmax = x0 + 1:9,
                        label = c("Relative\ncover", "Richness", "Shannon", "Richness", "Shannon",
                                  "Richness", "Shannon", "Richness", "Shannon"),
                        fill = tint(model.col, rep(0.3, 9)))

# cells (darker = higher relative influence, in bold the first 4 variables of each model)
cells <- data.frame()
for (j in 1:9) {
  v <- rel.inf.matrix[, j]
  top4 <- !is.na(v) & rank(-v, na.last = "keep", ties.method = "first") <= 4
  cells <- rbind(cells, data.frame(i = 1:length(var.order), j = j, v = v, bold = top4))
}
cells$fill <- "white"
ok <- !is.na(cells$v)
mx <- apply(rel.inf.matrix, 2, max, na.rm = TRUE)
cells$fill[ok] <- tint(model.col[cells$j[ok]], 0.08 + 0.80 * (cells$v[ok] / mx[cells$j[ok]])^0.8)
cells$label <- ifelse(is.na(cells$v), "–", sprintf("%.1f", cells$v))

# model properties
n <- length(var.order)
extra <- rbind(data.frame(i = n + 1, j = 1:9, label = n.pred),
               data.frame(i = n + 2, j = 1:9, label = format(n.trees, big.mark = ",")),
               data.frame(i = n + 3, j = 1:9, label = sprintf("%.2f", d2.tr)),
               data.frame(i = n + 4, j = 1:9, label = sprintf("%.2f", d2.cv)),
               data.frame(i = n + 5, j = 1:9, label = sprintf("%.2f", cv.corr)),
               data.frame(i = n + 6, j = 1:9, label = sprintf("%.2f", ss.corr)))

# names of the rows
rows <- data.frame(i = 1:(n + 6),
                   label = c(row.labels.fig[var.order], "Predictors (n)", "Trees (n)", "D²", "D² CV", "CV corr", "SS corr"))

Fig3 <- ggplot() +
  geom_rect(data = groups, aes(xmin = xmin + 0.03, xmax = xmax - 0.03, ymin = -hg, ymax = 0, fill = fill)) +
  geom_text(data = groups, aes(x = (xmin + xmax) / 2, y = -hg / 2, label = label),
            colour = "white", fontface = "bold", size = 3.2, lineheight = 0.9) +
  geom_rect(data = responses, aes(xmin = xmin + 0.03, xmax = xmax - 0.03, ymin = -hg - hs - 0.03, ymax = -hg - 0.03, fill = fill)) +
  geom_text(data = responses, aes(x = (xmin + xmax) / 2, y = -hg - hs / 2 - 0.03, label = label),
            size = 2.6, fontface = "bold", lineheight = 0.9) +
  geom_tile(data = cells, aes(x = x0 + j - 0.5, y = row.y(i), fill = fill), width = 0.97, height = h * 0.96) +
  geom_text(data = cells, aes(x = x0 + j - 0.5, y = row.y(i), label = label, fontface = ifelse(bold, "bold", "plain")), size = 2.9) +
  geom_text(data = extra, aes(x = x0 + j - 0.5, y = row.y(i), label = label), size = 2.9) +
  geom_text(data = rows, aes(x = x0 - 0.12, y = row.y(i), label = label), hjust = 1, size = 3.1) +
  geom_segment(aes(x = 0, xend = x0 + 9, y = y.top - n * h - 0.04, yend = y.top - n * h - 0.04), linewidth = 0.3) +
  scale_fill_identity() +
  coord_fixed(xlim = c(0, x0 + 9), ylim = c(y.min, 0), expand = FALSE) +
  theme_void()
Fig3
save.plot(Fig3, "plots/Figures/Figure 3", 7.6, 7.6 * (-y.min) / (x0 + 9))

# save also the values
rel_inf <- data.frame(Predictor = var.labels[var.order], round(rel.inf.matrix, 1), check.names = FALSE)
write.csv(rel_inf, "results/predictors_relative_influence.csv", row.names = FALSE)


### 2.2 Relative influence for each group (Figures S1-S4) ----

metric.labels <- c(VP_cover = "Relative cover", VP_rich = "Richness", VP_shan = "Shannon diversity",
                   LI_rich = "Species richness", LI_shan = "Shannon diversity",
                   DA_rich = "Richness", DA_shan = "Shannon diversity",
                   UA_rich = "Richness", UA_shan = "Shannon diversity")

# Create dataframe (the variables are ordered as in the first model of the group)
rel.inf.group <- function(ms) {
  rel_inf <- data.frame()
  for (k in ms) {
    x <- summary(M[[k]], plotit = FALSE)
    rel_inf <- rbind(rel_inf, data.frame(var = as.character(x$var), percentage = x$rel.inf, metric = metric.labels[[k]]))
  }
  first <- summary(M[[ms[1]]], plotit = FALSE)
  rel_inf$new_var <- factor(var.labels[rel_inf$var], levels = var.labels[as.character(first$var)])
  rel_inf$metric <- factor(rel_inf$metric, levels = unname(metric.labels[ms]))
  rel_inf
}
#VP
rel_inf.br.VP <- rel.inf.group(c("VP_cover", "VP_rich", "VP_shan"))
#LI
rel_inf.br.LI <- rel.inf.group(c("LI_rich", "LI_shan"))
#DA
rel_inf.br.DA <- rel.inf.group(c("DA_rich", "DA_shan"))
#UA
rel_inf.br.UA <- rel.inf.group(c("UA_rich", "UA_shan"))

# Create the bar plot (one color for each response variable)
plot.rel.inf <- function(rel_inf, palette, title) {
  ggplot(rel_inf, aes(new_var, percentage, fill = metric)) +
    geom_col(position = position_dodge(width = 0.8), width = 0.75) +
    scale_fill_manual(values = palette) +
    xlab(" ") + ylab("Relative Influence (%)") +
    theme_light() +
    theme(legend.position = 'bottom',
          legend.spacing.x = unit(0.5, 'cm'),
          axis.text.x = element_text(size = 12, angle = 45, hjust = 1),
          axis.text.y = element_text(size = 14),
          axis.title.y = element_text(size = 16),
          legend.title = element_text(size = 12),
          legend.text = element_text(size = 12),
          plot.margin = margin(6, 6, 6, 50)) +
    labs(fill = title)
}

RI_VP <- plot.rel.inf(rel_inf.br.VP, color_palettes$VP, "Diagnostic species:")
RI_VP
save.plot(RI_VP, "plots/Appendix_S1/Figure S1", 8, 5.5)

RI_LI <- plot.rel.inf(rel_inf.br.LI, color_palettes$LI, "Epiphytic lichens:")
RI_LI
save.plot(RI_LI, "plots/Appendix_S1/Figure S2", 8, 5.5)

RI_DA <- plot.rel.inf(rel_inf.br.DA, color_palettes$DA, "Deadwood arthropods:")
RI_DA
save.plot(RI_DA, "plots/Appendix_S1/Figure S3", 8, 5.5)

RI_UA <- plot.rel.inf(rel_inf.br.UA, color_palettes$UA, "Understorey arthropods:")
RI_UA
save.plot(RI_UA, "plots/Appendix_S1/Figure S4", 8, 5.5)


### 2.3 Partial dependency plots (Figures 4-7) ----

# values of the PDP (centered on 0), smooth = loess
pdp.data <- function(m, v) {
  g <- gbm::plot.gbm(m, match(v, m$var.names), return.grid = TRUE)
  x <- g[, 1]
  y <- g[, 2] - mean(g[, 2])
  fac <- is.factor(x) || is.character(x)   # site and habitat
  sm <- NULL
  if (!fac) {
    sm <- tryCatch(predict(loess(y ~ x, span = 0.3)), error = function(e) rep(NA, length(y)))
  }
  list(x = x, y = y, sm = sm, fac = fac, obs = m$gbm.call$dataframe[[v]])
}

# same y axis for all the plots of one model
ylim.pdp <- function(m, vars) {
  r <- c()
  for (v in vars) {
    d <- pdp.data(m, v)
    r <- c(r, d$y, d$sm)
  }
  r <- range(r, na.rm = TRUE)
  r + c(-1, 1) * 0.05 * diff(r)
}

# PDP of one variable: line = fitted function, dashed line = smooth, rug = data
pdp.panel <- function(m, v, colr, ylim, fs = 10, rug.col = "grey35", rug.lw = 0.45, lw = 0.3, lw.smooth = 0.3) {
  d <- pdp.data(m, v)
  ri <- summary(m, plotit = FALSE)
  pct <- ri$rel.inf[ri$var == v]   # relative influence for the title

  base <- theme_bw() +
    theme(panel.grid = element_blank(),
          axis.text = element_text(size = fs),
          axis.title = element_text(size = fs),
          axis.text.x = element_text(size = fs, angle = 45, hjust = 1),
          axis.title.x = element_text(size = fs, hjust = 0.5))

  if (d$fac) {
    # site and habitat: one segment for each level
    lv <- as.character(d$x)
    df <- data.frame(i = 1:length(lv), y = d$y)
    if (v == "siteID") {
      labs.x <- substr(lv, nchar(lv) - 1, nchar(lv))   # Keep only last two letters
    } else {
      labs.x <- ifelse(lv %in% names(habitat.short), habitat.short[lv], lv)
    }
    p <- ggplot(df) +
      geom_segment(aes(x = i - 0.35, xend = i + 0.35, y = y, yend = y), colour = colr, linewidth = 0.8) +
      scale_x_continuous(breaks = df$i, labels = labs.x) +
      base +
      theme(axis.text.x = element_text(size = if (v == "siteID") fs * 0.65 else fs * 0.75, angle = 45, hjust = 1,
                                       face = if (v == "habitat") "italic" else "plain"))
  } else {
    df <- data.frame(x = d$x, y = d$y, sm = d$sm)
    rug <- data.frame(x = d$obs[!is.na(d$obs)])
    p <- ggplot(df, aes(x, y)) +
      geom_rug(data = rug, aes(x = x), inherit.aes = FALSE, sides = "t", colour = rug.col, linewidth = rug.lw) +
      geom_line(colour = colr, linewidth = lw) +
      geom_line(aes(y = sm), colour = colr, linewidth = lw.smooth, linetype = "dashed") +
      base
    if (v %in% c("tree_richness_raw", "Trems_N_type", "decay_class")) {
      p <- p + scale_x_continuous(breaks = function(l) { b <- pretty(l); b[b == round(b)] })   # only integers
    }
  }

  p +
    labs(x = sprintf("%s\n(%s%%)", sub("Quadratic Mean ", "Quadratic Mean\n", var.labels[[v]]), formatC(pct, format = "f", digits = 1)),
         y = "Marginal effect") +
    coord_cartesian(ylim = ylim) +
    theme(plot.margin = margin(5, 9, 5, 5))
}

# Create PDP for the top 4 variables (without site and habitat, that are in the Appendix)
pdp.row <- function(k, colr, title) {
  m <- M[[k]]
  v <- as.character(summary(m, plotit = FALSE)$var)
  vs <- head(v[!v %in% c("siteID", "habitat")], 4)
  yl <- ylim.pdp(m, vs)
  PDP_1 <- pdp.panel(m, vs[1], colr, yl)
  PDP_2 <- pdp.panel(m, vs[2], colr, yl)
  PDP_3 <- pdp.panel(m, vs[3], colr, yl)
  PDP_4 <- pdp.panel(m, vs[4], colr, yl)
  r <- plot_grid(PDP_1, PDP_2, PDP_3, PDP_4, ncol = 4, align = "h")
  plot_grid(ggdraw() + draw_label(title, x = 0.01, hjust = 0, fontface = "bold", size = 11), r,
            ncol = 1, rel_heights = c(0.08, 1))
}

#### 2.3.1 Vascular Plants (Figure 4) ----
PDP_VP_1 <- pdp.row("VP_cover", col.line[["VP"]], "(a) Relative cover of diagnostic species")
PDP_VP_2 <- pdp.row("VP_rich",  col.line[["VP"]], "(b) Richness of diagnostic species")
PDP_VP_3 <- pdp.row("VP_shan",  col.line[["VP"]], "(c) Shannon diversity of diagnostic species")

#Plot grid
PDP_VP <- plot_grid(PDP_VP_1, PDP_VP_2, PDP_VP_3, ncol = 1) + theme(plot.margin = margin(5, 14, 5, 5))
save.plot(PDP_VP, "plots/Figures/Figure 4", 8, 3.6 * 3)

#### 2.3.2 Lichens (Figure 5) ----
PDP_LI_1 <- pdp.row("LI_rich", col.line[["LI"]], "(a) Species richness")
PDP_LI_2 <- pdp.row("LI_shan", col.line[["LI"]], "(b) Shannon diversity")

#Plot grid
PDP_LI <- plot_grid(PDP_LI_1, PDP_LI_2, ncol = 1) + theme(plot.margin = margin(5, 14, 5, 5))
save.plot(PDP_LI, "plots/Figures/Figure 5", 8, 3.6 * 2)

#### 2.3.3 Deadwood Arthropods (Figure 6) ----
PDP_DA_1 <- pdp.row("DA_rich", col.line[["DA"]], "(a) Richness")
PDP_DA_2 <- pdp.row("DA_shan", col.line[["DA"]], "(b) Shannon diversity")

#Plot grid
PDP_DA <- plot_grid(PDP_DA_1, PDP_DA_2, ncol = 1) + theme(plot.margin = margin(5, 14, 5, 5))
save.plot(PDP_DA, "plots/Figures/Figure 6", 8, 3.6 * 2)

#### 2.3.4 Understory Arthropods (Figure 7) ----
PDP_UA_1 <- pdp.row("UA_rich", col.line[["UA"]], "(a) Richness")
PDP_UA_2 <- pdp.row("UA_shan", col.line[["UA"]], "(b) Shannon diversity")

#Plot grid
PDP_UA <- plot_grid(PDP_UA_1, PDP_UA_2, ncol = 1) + theme(plot.margin = margin(5, 14, 5, 5))
save.plot(PDP_UA, "plots/Figures/Figure 7", 8, 3.6 * 2)


### 2.4 Full Partial dependency plots (Figures S5-S8) ----

# PDP of all the variables, text bigger and rug darker
pdp.full <- function(k, colr, file) {
  m <- M[[k]]
  vs <- as.character(summary(m, plotit = FALSE)$var)
  yl <- ylim.pdp(m, vs)
  plots <- list()
  for (v in vs) {
    plots[[v]] <- pdp.panel(m, v, colr, yl, fs = 12, rug.col = "grey30", rug.lw = 0.5, lw = 0.6, lw.smooth = 0.5)
  }
  #Plot grid
  p <- plot_grid(plotlist = plots, ncol = 3, align = "hv")
  save.plot(p, file, 9, 3.1 * ceiling(length(vs) / 3), dpi = 300)
}

#### 2.4.1 Vascular Plants (Figure S5) ----
pdp.full("VP_cover", col.line[["VP"]], "plots/Appendix_S1/Figure S5a")
pdp.full("VP_rich",  col.line[["VP"]], "plots/Appendix_S1/Figure S5b")
pdp.full("VP_shan",  col.line[["VP"]], "plots/Appendix_S1/Figure S5c")

#### 2.4.2 Lichens (Figure S6) ----
pdp.full("LI_rich", col.line[["LI"]], "plots/Appendix_S1/Figure S6a")
pdp.full("LI_shan", col.line[["LI"]], "plots/Appendix_S1/Figure S6b")

#### 2.4.3 Deadwood Arthropods (Figure S7) ----
pdp.full("DA_rich", col.line[["DA"]], "plots/Appendix_S1/Figure S7a")
pdp.full("DA_shan", col.line[["DA"]], "plots/Appendix_S1/Figure S7b")

#### 2.4.4 Understory Arthropods (Figure S8) ----
pdp.full("UA_rich", col.line[["UA"]], "plots/Appendix_S1/Figure S8a")
pdp.full("UA_shan", col.line[["UA"]], "plots/Appendix_S1/Figure S8b")
