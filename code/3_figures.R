# =============================================================================
# 3_figures.R
# Purpose : Figure 1 (article) and eFigures 1-6 (supplement), numbered in the
#           order they are cited. Legends sit beside each plot, outside the
#           plotting area. No encoding relies on colour alone: debt status is
#           shown by fill (solid, open, grey square) and shape.
# Devices : ragg if installed; otherwise Cairo; otherwise the platform's
#           native device (quartz on macOS) and the standard pdf() device.
# =============================================================================
log_line("3 figures: start")
# 2_analysis.R leaves its results in the list `obj`; run_all.R runs both scripts.
if (!exists("obj")) stop("Run 2_analysis.R before 3_figures.R (run_all.R does both).", call. = FALSE)
master <- read_csv(file.path(DER, "master_country_dataset.csv"), show_col_types = FALSE, guess_max = 1000)
s34 <- obj$s34; R <- obj$R; REF <- obj$REF
ghed_panel <- read_csv(file.path(DER, "ghed_panel_2010_2024.csv"), show_col_types = FALSE)
idx <- read_csv(file.path(DER, "index_universes.csv"), show_col_types = FALSE)

INK <- "#1b1b1b"; INK2 <- "#55534e"; GRID <- "#e6e5e1"; ZONE <- "#f1ede6"; ACCENT <- "#c4552b"

# ---- Device selection --------------------------------------------------------
has_ragg <- requireNamespace("ragg", quietly = TRUE)
has_cairo <- isTRUE(capabilities("cairo"))
pick_family <- function() {
  if (Sys.info()[["sysname"]] == "Darwin") return("Arial")
  fc <- tryCatch(system("fc-list : family", intern = TRUE, ignore.stderr = TRUE), error = function(e) character())
  if (any(grepl("Liberation Sans", fc))) return("Liberation Sans")
  if (any(grepl("Arial", fc))) return("Arial")
  "sans"
}
FAM_RASTER <- if (has_ragg || has_cairo || Sys.info()[["sysname"]] == "Darwin") pick_family() else "sans"
FAM_PDF <- if (has_cairo) pick_family() else "sans"       # pdf() only knows its own families
save_fig <- function(builder, name, w, h) {
  png_file <- file.path(OUT_F, paste0(name, ".png")); pdf_file <- file.path(OUT_F, paste0(name, ".pdf"))
  p_r <- builder(FAM_RASTER)
  if (has_ragg) {
    ggsave(png_file, p_r, width = w, height = h, dpi = 600, units = "in", device = ragg::agg_png, bg = "white")
  } else if (has_cairo) {
    ggsave(png_file, p_r, width = w, height = h, dpi = 600, units = "in", type = "cairo", bg = "white")
  } else {
    ggsave(png_file, p_r, width = w, height = h, dpi = 600, units = "in", bg = "white")
  }
  p_p <- builder(FAM_PDF)
  if (has_cairo) {
    ggsave(pdf_file, p_p, width = w, height = h, units = "in", device = cairo_pdf, bg = "white")
  } else {
    ggsave(pdf_file, p_p, width = w, height = h, units = "in", device = grDevices::pdf, useDingbats = FALSE, bg = "white")
  }
  invisible(p_r)
}
theme_paper <- function(fam, base = 9) {
  theme_minimal(base_size = base, base_family = fam) +
    theme(panel.grid.minor = element_blank(),
          panel.grid.major = element_line(colour = GRID, linewidth = 0.3),
          axis.title = element_text(colour = INK, size = base),
          axis.text = element_text(colour = INK2, size = base - 1),
          legend.position = "right", legend.title = element_text(size = base - 0.5, face = "bold"),
          legend.text = element_text(size = base - 1, colour = INK),
          legend.key.height = unit(0.9, "lines"),
          plot.title = element_blank(), plot.margin = margin(6, 6, 6, 6),
          strip.text = element_text(face = "bold", colour = INK, size = base - 0.5, hjust = 0))
}
short <- function(x) recode(x, "United Republic of Tanzania" = "Tanzania",
                            "Democratic Republic of the Congo" = "DR Congo",
                            "Bolivia (Plurinational State of)" = "Bolivia",
                            "Dominican Republic" = "Dominican Rep.", "Papua New Guinea" = "Papua New Guinea")
debt_levels <- c("High risk or in debt distress", "Low or moderate risk", "Not rated under LIC-DSF")

# ---- Figure 1: pledge share x SPAR; fill = debt distress, ring = epidemic hazard, area = US funding
# Debt distress is a graduated single-hue ramp (light to dark red) for the four LIC-DSF ratings;
# countries not rated under the framework are grey triangles. High epidemic hazard is a thick border
# in a contrasting hue (HAZ) over a white halo. * marks the countries with Ebola cases in 2026.
# The vertical axis is labelled "preparedness"; the legend defines it as the SPAR 2025 score. Explanations of the axes, the
# rating framework and INFORM sit in the article's figure legend, not in the figure.
DEBT_LEVELS <- c("Low", "Moderate", "High", "In debt distress", "Not rated")
# Ebola cases in 2026: DR Congo and Uganda (named in WHO's emergency declaration of 17 May 2026) and
# Kenya and Nigeria (imported cases reported by October 2026)
EBOLA_2026  <- c("COD", "UGA", "KEN", "NGA")
DEBT_FILL   <- setNames(c("#fee0d2", "#fc9272", "#de2d26", "#67000d", "#bdbdbd"), DEBT_LEVELS)
DEBT_SHAPE  <- setNames(c(21, 21, 21, 21, 24), DEBT_LEVELS)
LINE <- "#2b2b2b"; HAZ <- "#00a3a6"; ZONE1 <- "#f3ead9"; ZONE_INK <- "#8a5a12"
HAZ_STROKE <- 1.35
EPI_LAB <- "High epidemic hazard"
f1 <- s34 %>%
  mutate(debt5 = factor(coalesce(as.character(dsf_overall_risk), "Not rated"), levels = DEBT_LEVELS),
         debt = factor(debt_group, levels = debt_levels),
         lab = paste0(short(country), if_else(iso3 %in% EBOLA_2026, "*", "")))
check(all(!is.na(f1$debt5)) && sum(f1$debt5 %in% c("High", "In debt distress") & f1$screen_group) == 5 &&
        sum(f1$inform_epi_top_quartile & f1$screen_group) == 7,
      "Figure 1: of the 10 shaded-area countries, 5 are filled as high risk or in debt distress and 7 are ringed")
arrows <- f1 %>% filter(screen_group_dep20, !screen_group)
check(setequal(arrows$iso3, c("BDI", "CIV", "NER")), "three countries enter the group after a 20% depreciation")
X_LIM <- c(0.01, 80); Y_LIM <- c(25, 80)
SIZE_RANGE <- c(2.4, 7.5); SIZE_MAX <- 2100   # US$m; the largest programme is Nigeria's (US$2,078m)
check(all(f1$pledge_share_pct >= X_LIM[1] & f1$pledge_share_pct <= X_LIM[2] &
            f1$spar_2025 >= Y_LIM[1] & f1$spar_2025 <= Y_LIM[2]) && max(f1$us_funding_usd) / 1e6 <= SIZE_MAX,
      "all 34 countries lie inside Figure 1 limits and size scale")
fig1 <- function(fam, sized = TRUE) {
  pt <- function(sz) sz / .pt                     # font size in points -> ggplot text size
  pts_df <- arrange(f1, desc(us_funding_usd))
  ring_df <- filter(pts_df, inform_epi_top_quartile)
  # marker size as scale_size draws it (scales::area_pal), for ggrepel
  lab_df <- mutate(f1, psz = if (sized) SIZE_RANGE[1] + diff(SIZE_RANGE) * sqrt(us_funding_usd / 1e6 / SIZE_MAX) else 3.2,
                   lab_col = if_else(screen_group, INK, INK2), lab_face = if_else(screen_group, "bold", "plain"))
  m <- function(...) { a <- aes(...); if (sized) a$size <- rlang::quo(us_funding_usd / 1e6); a }
  fixed <- if (sized) list() else list(size = 3.2)
  p <- ggplot(f1, aes(pledge_share_pct, spar_2025)) +
    annotate("rect", xmin = PLEDGE_THRESHOLD, xmax = X_LIM[2], ymin = Y_LIM[1], ymax = SPAR_GLOBAL_MEAN, fill = ZONE1) +
    geom_vline(xintercept = PLEDGE_THRESHOLD, colour = LINE, linewidth = 0.6) +
    geom_hline(yintercept = SPAR_GLOBAL_MEAN, colour = LINE, linewidth = 0.6) +
    annotate("text", x = 0.0108, y = SPAR_GLOBAL_MEAN - 0.8, hjust = 0, vjust = 1, size = pt(8), family = fam,
             colour = LINE, fontface = "bold", label = sprintf("Preparedness average (%d)", SPAR_GLOBAL_MEAN)) +
    annotate("text", x = 76, y = 26.2, hjust = 1, vjust = 0, size = pt(8), family = fam, colour = ZONE_INK,
             fontface = "bold", lineheight = 0.95, label = "Pledge share ≥10%,\nbelow-average preparedness") +
    # Epidemic hazard: a thick blue border, set marker by marker so that each country's border is
    # drawn with its own marker (larger markers first), over a white halo that separates it from
    # neighbouring markers. The invisible layer only supplies the legend key.
    do.call(geom_point, c(list(data = ring_df, mapping = m(shape = debt5), fill = NA, colour = "white",
                               stroke = HAZ_STROKE + 1.4, show.legend = FALSE), fixed)) +
    do.call(geom_point, c(list(data = pts_df, mapping = m(fill = debt5, shape = debt5),
                               colour = if_else(pts_df$inform_epi_top_quartile, HAZ, INK),
                               stroke = if_else(pts_df$inform_epi_top_quartile, HAZ_STROKE, 0.3), alpha = 0.92), fixed)) +
    do.call(geom_point, c(list(data = ring_df, mapping = m(shape = debt5, colour = EPI_LAB), fill = NA, alpha = 0,
                               show.legend = c(colour = TRUE, shape = FALSE, size = FALSE, fill = FALSE)), fixed)) +
    # One label layer, so that labels avoid each other; point.size tells ggrepel each marker's size.
    # The ten countries in the shaded area are labelled in bold black, the others in grey.
    geom_text_repel(data = lab_df, aes(label = lab, point.size = psz), size = pt(7), family = fam,
                    colour = lab_df$lab_col, fontface = lab_df$lab_face,
                    min.segment.length = 0.15, segment.size = 0.2, segment.colour = "#8a877f",
                    box.padding = 0.22, point.padding = 0.1, max.overlaps = Inf, seed = 11, force = 2,
                    force_pull = 0.6, max.iter = 20000, bg.colour = "white", bg.r = 0.08) +
    scale_x_log10(breaks = c(0.01, 0.1, 1, 10, 50), labels = c("0.01%", "0.1%", "1%", "10%", "50%"),
                  limits = X_LIM, expand = expansion(mult = 0.01)) +
    scale_y_continuous(limits = Y_LIM, breaks = seq(30, 80, 10), expand = expansion(mult = 0.01)) +
    scale_fill_manual(values = DEBT_FILL, drop = FALSE, name = "Debt distress rating") +
    scale_shape_manual(values = DEBT_SHAPE, drop = FALSE, name = "Debt distress rating") +
    scale_colour_manual(values = setNames(HAZ, EPI_LAB), name = NULL) +
    guides(fill = guide_legend(order = 1, override.aes = list(size = 3.6, stroke = 0.3)),
           shape = guide_legend(order = 1),
           colour = guide_legend(order = 2, override.aes = list(shape = 21, size = 3.6, fill = "white", stroke = HAZ_STROKE, alpha = 1))) +
    labs(x = "Average annual partner commitment, as share of 2023 government health spending",
         y = "Preparedness score (0-100)") +
    theme_paper(fam, 9) +
    theme(axis.text = element_text(size = 7, colour = INK2), legend.text = element_text(size = 8, colour = INK),
          legend.title = element_text(size = 9, face = "bold"))
  # Size grows with funding (area-based scale from zero) but never falls below 2.4, so that the
  # fill and ring of countries with small programmes stay legible.
  if (sized) p <- p + scale_size(range = SIZE_RANGE, limits = c(0, SIZE_MAX), breaks = c(100, 500, 1000, 2000),
                                 labels = c("US$100m", "US$500m", "US$1bn", "US$2bn"),
                                 name = "Planned US funding") +
    guides(size = guide_legend(order = 3, override.aes = list(fill = "white", shape = 21, stroke = 0.3)))
  p
}
p1 <- save_fig(fig1, "Figure1_pledge_share_preparedness_debt", 7.2, 5.0)
built <- ggplot_build(p1)
pts <- built$data[[which(vapply(p1$layers, function(l) inherits(l$geom, "GeomPoint"), logical(1)))[2]]]  # [1] halo, [3] legend key
check(nrow(pts) == 34 && all(is.finite(pts$x) & is.finite(pts$y)), "Figure 1 draws all 34 points")
write_csv(f1 %>% transmute(iso3, country, label = lab, pledge_share_pct, pledge_dep20_pct, spar_2025,
                           us_funding_usd, debt_rating = as.character(debt5), debt_group, pf_single_n, screen_group,
                           screen_group_dep20, inform_epi_hazard, inform_epi_top_quartile, inform_zoonoses,
                           inform_zoon_top_quartile, inform_epidemic_risk, inform_risk_class,
                           ebola_cases_2026 = iso3 %in% EBOLA_2026),
          file.path(OUT_T, "Figure1_data.csv"), na = "")

# ---- eFigure 2: the same screen with the two external indices ------------------
ef1 <- bind_rows(
  f1 %>% transmute(iso3, lab, pledge_share_pct, us_funding_usd, debt5, inform_epi_top_quartile, score = ghs_overall_2021,
                   ref = REF$GHS_MEDIAN_2021,
                   panel = sprintf("A  Global Health Security Index 2021 (34 agreements; index median %.1f)", REF$GHS_MEDIAN_2021)),
  f1 %>% filter(!is.na(ahs_overall_2026)) %>%
    transmute(iso3, lab, pledge_share_pct, us_funding_usd, debt5, inform_epi_top_quartile, score = ahs_overall_2026,
              ref = REF$AHS_MEDIAN_2026,
              panel = sprintf("B  Africa Health Security Index 2026 (25 agreements; index median %.2f)", REF$AHS_MEDIAN_2026)))
check(sum(!is.na(ef1$score)) == 59, "eFigure 2 draws 34 + 25 points")
efig1 <- function(fam) {
  refs <- ef1 %>% distinct(panel, ref)
  ef_pts <- arrange(ef1, panel, desc(us_funding_usd))
  ef_lab <- ef1 %>% filter(pledge_share_pct >= 5 | score > 50) %>%
    left_join(select(f1, iso3, screen_group), by = "iso3") %>%
    mutate(psz = SIZE_RANGE[1] + diff(SIZE_RANGE) * sqrt(us_funding_usd / 1e6 / SIZE_MAX),
           lab_col = if_else(screen_group, INK, INK2), lab_face = if_else(screen_group, "bold", "plain"))
  ggplot(ef1, aes(pledge_share_pct, score)) +
    geom_rect(data = refs, aes(xmin = PLEDGE_THRESHOLD, xmax = 80, ymin = 15, ymax = ref), inherit.aes = FALSE, fill = ZONE1) +
    geom_hline(data = refs, aes(yintercept = ref), colour = INK2, linewidth = 0.3, linetype = "22") +
    geom_vline(xintercept = PLEDGE_THRESHOLD, colour = INK2, linewidth = 0.3, linetype = "22") +
    geom_point(data = filter(ef_pts, inform_epi_top_quartile), aes(size = us_funding_usd / 1e6, shape = debt5),
               fill = NA, colour = "white", stroke = HAZ_STROKE + 1.4, show.legend = FALSE) +
    geom_point(data = ef_pts, aes(size = us_funding_usd / 1e6, fill = debt5, shape = debt5),
               colour = if_else(ef_pts$inform_epi_top_quartile, HAZ, INK),
               stroke = if_else(ef_pts$inform_epi_top_quartile, HAZ_STROKE, 0.3), alpha = 0.92) +
    geom_point(data = filter(ef_pts, inform_epi_top_quartile), aes(size = us_funding_usd / 1e6, shape = debt5, colour = EPI_LAB),
               fill = NA, alpha = 0, show.legend = c(colour = TRUE, shape = FALSE, size = FALSE, fill = FALSE)) +
    geom_text_repel(data = ef_lab, aes(label = lab, point.size = psz), size = 7 / .pt, family = fam,
                    colour = ef_lab$lab_col, fontface = ef_lab$lab_face, min.segment.length = 0.15,
                    segment.size = 0.2, segment.colour = "#8a877f", box.padding = 0.22, point.padding = 0.1,
                    max.overlaps = Inf, seed = 7, force = 2, force_pull = 0.6, max.iter = 20000,
                    bg.colour = "white", bg.r = 0.08) +
    facet_wrap(~ panel, ncol = 1) +
    scale_x_log10(breaks = c(0.01, 0.1, 1, 10, 50), labels = c("0.01%", "0.1%", "1%", "10%", "50%"), limits = c(0.01, 80)) +
    scale_y_continuous(limits = c(15, 65), breaks = seq(20, 60, 10)) +
    scale_size(range = SIZE_RANGE, limits = c(0, SIZE_MAX), breaks = c(100, 500, 1000, 2000),
               labels = c("US$100m", "US$500m", "US$1bn", "US$2bn"), name = "Planned US funding") +
    scale_fill_manual(values = DEBT_FILL, drop = FALSE, name = "Debt distress rating") +
    scale_shape_manual(values = DEBT_SHAPE, drop = FALSE, name = "Debt distress rating") +
    scale_colour_manual(values = setNames(HAZ, EPI_LAB), name = NULL) +
    guides(fill = guide_legend(order = 1, override.aes = list(size = 3.4, stroke = 0.3)), shape = guide_legend(order = 1),
           colour = guide_legend(order = 2, override.aes = list(shape = 21, size = 3.4, fill = "white", stroke = HAZ_STROKE, alpha = 1)),
           size = guide_legend(order = 3, override.aes = list(fill = "white", shape = 21, stroke = 0.3))) +
    labs(x = "Average annual partner commitment, as share of 2023 government health spending",
         y = "Index score (0-100)") +
    theme_paper(fam, 8.5)
}
save_fig(efig1, "eFigure2_external_indices", 7.4, 9.4)

# ---- eFigure 3: preparedness by agreement status --------------------------------
ef2 <- idx %>% mutate(group = factor(if_else(agreement, "Agreement", "No agreement"), levels = c("No agreement", "Agreement")),
                      panel = if_else(index == "GHS 2021", "A  Global Health Security Index 2021 (195 countries)",
                                      "B  Africa Health Security Index 2026 (54 countries)"))
ef2s <- ef2 %>% group_by(panel, group) %>%
  summarise(n = n(), p25 = quantile(score, .25), med = median(score), p75 = quantile(score, .75), .groups = "drop")
ef2r <- tibble(panel = unique(ef2$panel)[order(unique(ef2$panel))], ref = c(REF$GHS_MEDIAN_2021, REF$AHS_MEDIAN_2026))
efig2 <- function(fam) {
  ggplot(ef2, aes(score, group)) +
    geom_vline(data = ef2r, aes(xintercept = ref), linetype = "22", colour = INK2, linewidth = 0.35) +
    geom_point(aes(shape = group), position = position_jitter(width = 0, height = 0.13, seed = 101),
               size = 1.4, colour = INK2, alpha = 0.7) +
    geom_segment(data = ef2s, aes(x = p25, xend = p75, y = as.numeric(group) - 0.3, yend = as.numeric(group) - 0.3),
                 inherit.aes = FALSE, linewidth = 1, colour = INK) +
    geom_point(data = ef2s, aes(x = med, y = as.numeric(group) - 0.3), inherit.aes = FALSE, shape = 23,
               fill = "white", colour = INK, size = 2.4, stroke = 0.8) +
    geom_text(data = ef2s, aes(x = 98, y = group, label = paste0("n = ", n)), inherit.aes = FALSE, hjust = 1,
              size = 2.5, family = fam, colour = INK2) +
    facet_wrap(~ panel, ncol = 1) +
    scale_shape_manual(values = c(`No agreement` = 1, Agreement = 16), name = NULL) +
    scale_x_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
    labs(x = "Index score (0-100)", y = NULL) + theme_paper(fam, 8.5) +
    theme(panel.grid.major.y = element_blank(), legend.position = "none")
}
save_fig(efig2, "eFigure3_preparedness_by_agreement_status", 7, 4.6)

# ---- eFigure 1: threshold x measure grid ------------------------------------------
gr <- obj$grid %>% mutate(measure = factor(measure, levels = rev(unique(measure))),
                          lab = paste0(n, " of ", eligible, "\n(", n_in_primary, " in main group)"))
efig3 <- function(fam) {
  ggplot(gr, aes(factor(threshold), measure)) +
    geom_tile(fill = "#f4f2ee", colour = "white", linewidth = 0.8) +
    geom_text(aes(label = lab), size = 2.6, family = fam, colour = INK, lineheight = 0.9) +
    labs(x = "Pledge share threshold (% of 2023 domestic government health spending)", y = NULL) +
    theme_paper(fam, 8.5) + theme(panel.grid = element_blank())
}
save_fig(efig3, "eFigure1_threshold_grid", 7, 2.6)

# ---- eFigure 4: US funding for four outbreak-related functions --------------------
hs <- obj$hs %>% mutate(lab = paste0(short(country), if_else(term_years == 3, " (agreement ends 2028)", "")),
                        p2026 = 100 * hs_2026 / gghed_usd_2023, p2030 = 100 * hs_2030 / gghed_usd_2023) %>%
  arrange(p2026) %>% mutate(lab = factor(lab, levels = lab))
efig4 <- function(fam) {
  ggplot(hs, aes(y = lab)) +
    geom_segment(aes(x = p2030, xend = p2026, yend = lab), colour = INK2, linewidth = 0.5) +
    geom_point(aes(x = p2026, shape = "2026"), size = 2.1, fill = INK, colour = INK) +
    geom_point(aes(x = p2030, shape = "2030"), size = 2.1, fill = "white", colour = INK, stroke = 0.5) +
    scale_shape_manual(values = c(`2026` = 21, `2030` = 21), name = "Planned year",
                       guide = guide_legend(override.aes = list(fill = c(INK, "white")))) +
    labs(x = "Planned US funding for surveillance and outbreak response, laboratories, health workforce and data systems\nas % of 2023 domestic government health spending",
         y = NULL) + theme_paper(fam, 8)
}
save_fig(efig4, "eFigure4_us_outbreak_functions", 7, 4.4)

# ---- eFigure 5: domestic government health spending trends, screening group ------
grp_iso <- s34$iso3[s34$screen_group]
ef5 <- ghed_panel %>% filter(iso3 %in% grp_iso, year >= TREND_START, year <= GHED_BASE_YEAR, !is.na(gghed_usd)) %>%
  group_by(iso3) %>% arrange(year) %>%
  mutate(base_year = first(year), `Current US dollars` = 100 * gghed_usd / first(gghed_usd),
         `Constant local currency` = 100 * gghed_real_ncu / first(gghed_real_ncu)) %>% ungroup() %>%
  mutate(location = paste0(short(location), if_else(base_year > TREND_START, paste0(" (", base_year, " = 100)"), ""))) %>%
  select(iso3, location, year, `Current US dollars`, `Constant local currency`) %>%
  pivot_longer(c(`Current US dollars`, `Constant local currency`), names_to = "measure", values_to = "index")
check(n_distinct(ef5$iso3) == 10, "eFigure 5 shows all 10 group countries")
efig5 <- function(fam) {
  ggplot(ef5, aes(year, index, linetype = measure)) +
    geom_hline(yintercept = 100, colour = INK2, linewidth = 0.3) +
    geom_line(linewidth = 0.55, colour = INK) +
    facet_wrap(~ location, ncol = 4, scales = "free_y") +
    scale_linetype_manual(values = c("solid", "22"), name = NULL) +
    scale_x_continuous(breaks = c(2015, 2019, 2023)) +
    labs(x = NULL, y = "Domestic government health spending (2015 = 100 unless stated)") + theme_paper(fam, 8) +
    theme(legend.position = "bottom")
}
save_fig(efig5, "eFigure5_spending_trends_group", 7.2, 5.4)

# ---- eFigure 6: country profiles (seven criteria) ----------------------------------
prof <- s34 %>% arrange(pledge_share_pct) %>% mutate(lab = factor(short(country), levels = short(country))) %>%
  transmute(lab,
            v1 = if_else(pledge_share_pct < 1, sprintf("%.2f", pledge_share_pct), sprintf("%.1f", pledge_share_pct)), f1 = high_pledge,
            v2 = sprintf("%.0f", spar_2025), f2 = spar_below_global,
            v3 = sprintf("%.1f", ghs_overall_2021), f3 = ghs_below_median,
            v4 = sprintf("%.0f", ext_che_2023), f4 = ext_che_2023 >= 25,
            v5 = recode(as.character(dsf_overall_risk), "In debt distress" = "Distress", .missing = "Not rated"), f5 = dsf_high_or_distress %in% TRUE,
            v6 = sprintf("%.0f", hwf_dnm_per10k), f6 = hwf_below_sdg_threshold %in% TRUE,
            v7 = if_else(pf_single_n > 0, sprintf("$%.0fm", pf_single_grant_usd / 1e6), "None"), f7 = pf_single_n == 0)
crit <- c("Pledge share\n(% of 2023\nspending)", "SPAR\n2025", "GHS\n2021", "External share\nof health\nspending (%)",
          "Debt distress\nrating", "Doctors, nurses\nand midwives\nper 10 000", "Pandemic Fund\nsingle-country\naward")
tiles <- map_dfr(1:7, function(i) tibble(lab = prof$lab, ind = crit[i], val = prof[[paste0("v", i)]],
                                         flag = coalesce(prof[[paste0("f", i)]], FALSE))) %>%
  mutate(ind = factor(ind, levels = crit))
efig6 <- function(fam) {
  ggplot(tiles, aes(ind, lab)) +
    geom_tile(aes(fill = flag), colour = "white", linewidth = 0.6) +
    geom_text(aes(label = val), size = 2.2, family = fam, colour = INK) +
    scale_fill_manual(values = c(`FALSE` = "#f4f3f0", `TRUE` = "#e9b9a2"),
                      labels = c("Criterion not met", "Criterion met"), name = NULL) +
    scale_x_discrete(position = "top") + labs(x = NULL, y = NULL) + theme_paper(fam, 8) +
    theme(panel.grid = element_blank(), axis.text.x.top = element_text(size = 6.6, colour = INK),
          axis.ticks = element_blank(), legend.position = "right")
}
save_fig(efig6, "eFigure6_country_profiles", 7.4, 7.6)

log_line("3 figures: done;", length(list.files(OUT_F, pattern = "\\.png$")), "PNG and",
         length(list.files(OUT_F, pattern = "\\.pdf$")), "PDF files")
