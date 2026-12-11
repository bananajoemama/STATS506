# 03_figures.R -- figures and tables from output/results.rds
suppressMessages({ library(dplyr); library(tidyr); library(ggplot2) })

r    <- readRDS(Sys.getenv("RES", "output/results.rds"))
inst <- r$inst
per_short <- c("Pre (2014-18)" = "2014-18", "Acute (2021-22)" = "2021-22", "Post (2024)" = "2024")
party_cols <- c(Democrat = "#2b6cb0", Independent = "#8a8a8a", Republican = "#c53030")

theme_rep <- theme_minimal(base_size = 9) +
  theme(panel.grid.minor = element_blank(), legend.position = "bottom",
        strip.text = element_text(face = "bold"), legend.title = element_blank())

# ---- Figure 1: predicted P(great deal) by period x party, per institution -----
p1d <- bind_rows(lapply(names(inst), function(v)
  r$main[[v]]$preds |> mutate(inst = inst[v]))) |>
  mutate(inst = factor(inst, levels = unname(r$inst)),
         period = factor(per_short[as.character(period)], levels = per_short))

f1 <- ggplot(p1d, aes(period, estimate, colour = party, group = party)) +
  geom_line(position = position_dodge(0.25), linewidth = 0.6) +
  geom_pointrange(aes(ymin = conf.low, ymax = conf.high),
                  position = position_dodge(0.25), size = 0.25) +
  facet_wrap(~inst, nrow = 1) +
  scale_colour_manual(values = party_cols) +
  scale_y_continuous(labels = scales::percent, limits = c(0, NA)) +
  labs(x = NULL, y = "P(\"a great deal\" of confidence)") + theme_rep
ggsave("output/figures/fig1_predictions.pdf", f1, width = 7, height = 2.6)
ggsave("output/figures/fig1_predictions.png", f1, width = 7, height = 2.6, dpi = 200)

# ---- Figure A1: change in Rep-Dem gap by education ----------------------------
a1d <- bind_rows(lapply(names(inst), function(v)
  r$main[[v]]$did_edu |> mutate(inst = inst[v]))) |>
  filter(!grepl("minus", contrast)) |>
  mutate(college = factor(sub(" (Acute|Post).*", "", contrast), levels = c("No BA", "BA+")),
         contrast = sub("^(No BA|BA\\+) ", "", contrast),
         inst = factor(inst, levels = unname(r$inst)),
         contrast = recode(contrast, "Acute - Pre" = "2021-22 vs. 2014-18",
                           "Post - Pre" = "2024 vs. 2014-18"))

fa1 <- ggplot(a1d, aes(estimate, inst, colour = college)) +
  geom_vline(xintercept = 0, linetype = 2, colour = "grey50") +
  geom_pointrange(aes(xmin = conf.low, xmax = conf.high),
                  position = position_dodge(0.5), size = 0.25) +
  facet_wrap(~contrast) +
  scale_colour_manual(values = c("No BA" = "#d69e2e", "BA+" = "#553c9a")) +
  scale_x_continuous(labels = function(x) paste0(round(100 * x), " pp")) +
  labs(x = "Change in Republican - Democrat gap in P(great deal)", y = NULL) +
  theme_rep
ggsave("output/figures/figA1_education.pdf", fa1, width = 6.5, height = 2.6)
ggsave("output/figures/figA1_education.png", fa1, width = 6.5, height = 2.6, dpi = 200)

# ---- Tables ---------------------------------------------------------------------
fmt <- function(est, lo, hi) sprintf("%.1f [%.1f, %.1f]", 100 * est, 100 * lo, 100 * hi)
star <- function(p) ifelse(p < .001, "***", ifelse(p < .01, "**", ifelse(p < .05, "*", "")))

tab1 <- bind_rows(lapply(names(inst), function(v) {
  g  <- r$main[[v]]$gap
  dd <- r$main[[v]]$did
  tibble(Institution = inst[v],
         `Gap 2014-18` = fmt(g$estimate[1], g$conf.low[1], g$conf.high[1]),
         `Gap 2021-22` = fmt(g$estimate[2], g$conf.low[2], g$conf.high[2]),
         `Gap 2024`    = fmt(g$estimate[3], g$conf.low[3], g$conf.high[3]),
         `Δ 2021-22 vs pre` = paste0(sprintf("%.1f", 100 * dd$estimate[1]), star(dd$p.value[1])),
         `Δ 2024 vs pre`    = paste0(sprintf("%.1f", 100 * dd$estimate[2]), star(dd$p.value[2])),
         `Δ 2024 vs 2021-22` = paste0(sprintf("%.1f", 100 * dd$estimate[3]), star(dd$p.value[3])),
         n = r$main[[v]]$n)
}))

sens_row <- function(res, lab) bind_rows(lapply(names(inst), function(v) {
  dd <- res[[v]]$did
  tibble(Specification = lab, Institution = inst[v],
         `Δ 2021-22 vs pre` = paste0(sprintf("%.1f (%.1f)", 100 * dd$estimate[1], 100 * dd$std.error[1]), star(dd$p.value[1])),
         `Δ 2024 vs pre`    = paste0(sprintf("%.1f (%.1f)", 100 * dd$estimate[2], 100 * dd$std.error[2]), star(dd$p.value[2])),
         n = res[[v]]$n)
}))
tabA_sens <- bind_rows(sens_row(r$main, "Main"),
                       sens_row(r$s_nomode, "No mode control"),
                       sens_row(r$s_inper, "In-person only"),
                       sens_row(r$s_strict, "Strict party ID"))

tabA_edu <- bind_rows(lapply(names(inst), function(v) {
  dd <- r$main[[v]]$did_edu
  tibble(Institution = inst[v], Contrast = dd$contrast,
         Estimate = paste0(sprintf("%.1f (%.1f)", 100 * dd$estimate, 100 * dd$std.error), star(dd$p.value)))
})) |> pivot_wider(names_from = Contrast, values_from = Estimate)

tabA_ord <- r$ord |>
  mutate(cell = paste0(sprintf("%.2f (%.2f)", logodds, se), star(2 * pnorm(-abs(logodds / se))))) |>
  select(Institution = inst, group, contrast, cell, wald_p) |>
  pivot_wider(names_from = c(group, contrast), values_from = cell, names_sep = ": ") |>
  mutate(`Wald p (period × party)` = formatC(wald_p, format = "e", digits = 1)) |>
  select(-wald_p)

tabA_web <- r$web_check |>
  mutate(cell = sprintf("%.1f (%.1f)", 100 * estimate, 100 * std.error)) |>
  select(Institution = inst, period, cell) |>
  pivot_wider(names_from = period, values_from = cell)

saveRDS(list(tab1 = tab1, tabA_sens = tabA_sens, tabA_edu = tabA_edu,
             tabA_ord = tabA_ord, tabA_web = tabA_web), "output/tables/tables.rds")
print(tab1, width = 200); print(tabA_edu, width = 200); print(tabA_ord, width = 200)
print(tabA_sens, n = 50, width = 200); print(tabA_web)
