# Run from the repository root after train.R to regenerate publication panels.
library(ggplot2)
library(patchwork)
out <- "analysis/results"
fig <- "man/figures"
dir.create(fig, recursive = TRUE, showWarnings = FALSE)
ink <- "#312F2A"
forest <- "#346C68"
clay <- "#AF503C"
muted <- "#625D54"
paper <- "#FFFFFF"
text_theme <- theme_minimal(base_size = 11, base_family = "sans") +
  theme(panel.grid.minor = element_blank(), panel.grid.major = element_line(colour = "#E6E1DA"),
        plot.title = element_text(face = "bold", colour = ink, size = 13, margin = margin(b=6)),
        axis.title = element_text(colour = ink), axis.text = element_text(colour = ink),
        legend.title = element_text(size = 9), legend.text = element_text(size = 9),
        plot.margin = margin(10, 12, 8, 8), plot.background = element_rect(fill = paper, colour=NA))
save_plot <- function(file, plot, w, h) {
  ggsave(file.path(fig, file), plot, width = w, height = h, units = "in",
         dpi = 230, device = ragg::agg_png, bg = paper)
}
short <- c("A. andre (CSV)", "A. hylaedactylus", "A. trivittata", "H. minuta",
           "H. cinerascens", "H. cordobae", "L. fuscus", "O. oophagus",
           "R. granulosa", "S. ruber")
# Preserve source spelling on the figure. The CSV uses AdenomeraAndre.
dictionary <- read.csv(file.path(out, "by_species.csv"))
classes <- dictionary$species
stopifnot(length(classes) == length(short))
names(short) <- classes
cm <- as.matrix(read.csv(file.path(out, "confusion.csv"), row.names = 1, check.names = FALSE))
cells <- as.data.frame(as.table(cm), stringsAsFactors = FALSE)
names(cells) <- c("truth", "prediction", "n")
cells$rate <- cells$n / rowSums(cm)[cells$truth]
cells$truth <- factor(cells$truth, levels = rev(classes))
cells$prediction <- factor(cells$prediction, levels = classes)
heat <- ggplot(cells, aes(prediction, truth)) +
  geom_tile(aes(fill = rate), colour = "white", linewidth = 0.8) +
  geom_text(aes(label = ifelse(n > 0, n, ""), colour = rate > 0.55), size = 3.5) +
  scale_fill_gradient(low = "#F4F0E9", high = forest, limits = c(0, 1),
                      breaks = c(0, 0.5, 1), labels = c("0", "50", "100")) +
  scale_colour_manual(values = c("TRUE" = "white", "FALSE" = ink), guide = "none") +
  scale_y_discrete(labels = short) + scale_x_discrete(labels = short) +
  labs(x = "Predicted species", y = "Reference species", fill = "Within row (%)") +
  text_theme + theme(panel.grid = element_blank(), axis.text.x = element_text(angle=35, hjust=1),
                     legend.position = "top", legend.justification = "right")
save_plot("confusion.png", heat, 7.5, 4.9)

curve <- readRDS(file.path(out, "curves.rds"))
curve$species <- factor(curve$species, levels = classes)
palette <- c("#A6442E", "#005C58", "#CC798D", "#2B767D", "#763965", "#135086",
             "#5D6726", "#7E5336", "#907300", "#3C444A")
legend <- scale_colour_manual(values = setNames(palette, classes), breaks = classes,
                              labels = short, name = NULL, drop = FALSE)
roc <- ggplot(curve, aes(fpr, recall, colour = species)) +
  geom_abline(intercept = 0, slope = 1, linetype = 2, colour = "#807A71") +
  geom_path(linewidth = 0.6) + legend + coord_cartesian(xlim = c(0,1), ylim=c(0,1)) +
  labs(title = "A   Receiver operating characteristic", x = "False-positive rate", y = "True-positive rate") +
  text_theme
pr <- ggplot(curve, aes(recall, precision, colour = species)) +
  geom_step(direction = "vh", linewidth = 0.6) + legend +
  coord_cartesian(xlim=c(0,1), ylim=c(0,1)) +
  labs(title = "B   Precision-recall", x = "Recall", y = "Precision") + text_theme
combined <- (roc + pr + plot_layout(guides = "collect")) &
  theme(legend.position = "bottom") & guides(colour = guide_legend(nrow = 2, byrow=TRUE))
save_plot("discrimination.png", combined, 9.5, 4.35)

perm <- read.csv(file.path(out, "permutation.csv"))
shap <- read.csv(file.path(out, "shap_global.csv"))
top <- function(df, variable, count = 8L) {
  z <- df[order(df[[variable]], decreasing=TRUE)[seq_len(min(count, nrow(df)))], ]
  z$feature <- factor(z$feature, levels = rev(z$feature))
  z
}
perm_top <- top(perm, "mean_drop")
shap_top <- top(shap, "mean_abs_true_margin")
imp <- ggplot(perm_top, aes(mean_drop * 100, feature)) +
  geom_segment(aes(x = 0, xend = mean_drop * 100, yend = feature), colour = "#D1DDD8",
               linewidth = 2.2) +
  geom_errorbar(aes(xmin=(mean_drop-sd_drop)*100, xmax=(mean_drop+sd_drop)*100),
                orientation="y", width=0.22, colour = forest) +
  geom_point(size = 2.6, colour = forest) +
  labs(title = "A   Permuting raw coefficients", x = "Drop in recording-balanced macro recall (pp)", y=NULL) +
  text_theme + theme(panel.grid.major.y=element_blank())
att <- ggplot(shap_top, aes(mean_abs_true_margin, feature)) +
  geom_col(width = 0.6, fill = clay) +
  labs(title = "B   TreeSHAP on the true-class score", x = "Mean absolute contribution (margin units)", y=NULL) +
  text_theme + theme(panel.grid.major.y=element_blank())
save_plot("importance.png", imp + att, 9.4, 3.8)

case <- read.csv(file.path(out, "shap_case.csv"))
local <- read.csv(file.path(out, "shap_local.csv"))
local <- local[local$feature != "BIAS", ]
top5 <- head(order(abs(local$contribution), decreasing=TRUE), 5)
bar <- rbind(local[top5, c("feature","contribution")],
             data.frame(feature = "Other features (net)", contribution = sum(local$contribution[-top5])))
bar$feature <- factor(bar$feature, levels=rev(bar$feature))
case_plot <- ggplot(bar, aes(contribution, feature, fill=contribution >= 0)) +
  geom_vline(xintercept=0, colour="#686156", linewidth=0.5) +
  geom_col(width=0.6) + scale_fill_manual(values=c("TRUE"=forest,"FALSE"=clay), guide="none") +
  labs(x="Contribution to the predicted-class margin", y=NULL) + text_theme +
  theme(panel.grid.major.y=element_blank())
save_plot("case.png", case_plot, 6.8, 2.6)

# Split structure is explicit: only the development branch feeds model choice.
nodes <- data.frame(
  x = c(0.50, 0.25, 0.75, 0.25, 0.75, 0.50),
  y = c(0.91, 0.68, 0.68, 0.45, 0.45, 0.17),
  title = c("One row per syllable", "Development set", "Locked test set",
            "Fit the selected model", "Score unseen recordings", "Inspect and deploy"),
  detail = c("7,195 syllables  /  60 recording IDs  /  10 species",
             "45 IDs  /  5,191 syllables\nThree grouped folds; eight candidates",
             "15 IDs  /  2,004 syllables\nAll ten species represented",
             "22 coefficients + three RMS summaries\nDepth 4; 120 boosting rounds",
             "Confusion, ROC, PR and baselines\nResample whole IDs for uncertainty",
             "Permutation + TreeSHAP on test syllables\nOne frozen booster shared by Shiny and the R package"),
  w = c(.64,.46,.46,.46,.46,.70), h = c(.13,.16,.16,.16,.16,.16))
edges <- data.frame(x=c(.50,.50,.25,.75,.49,.25,.75),
                    y=c(.835,.835,.595,.595,.45,.365,.365),
                    xend=c(.25,.75,.25,.75,.51,.47,.53),
                    yend=c(.77,.77,.54,.54,.45,.26,.26))
workflow <- ggplot() +
  geom_segment(data=edges,aes(x,y,xend=xend,yend=yend),colour=muted,
               linewidth=.46, arrow=grid::arrow(length=grid::unit(.085,"inches"),type="closed")) +
  geom_rect(data=nodes,aes(xmin=x-w/2,xmax=x+w/2,ymin=y-h/2,ymax=y+h/2),
            fill="#F7F4ED", colour="#C8C0B3", linewidth=.45) +
  geom_text(data=nodes,aes(x,y=y+.027,label=title), colour=ink, fontface="bold",size=4) +
  geom_text(data=nodes,aes(x,y=y-.026,label=detail), colour=ink,size=3.1,lineheight=.98) +
  coord_cartesian(xlim=c(0,1),ylim=c(.05,1),expand=FALSE) +
  theme_void() + theme(plot.background=element_rect(fill="white",colour=NA))
save_plot("workflow.png",workflow,8.1,4.0)
