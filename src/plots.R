# =============================================================================
# MODELO BOP-CONSTRAINED + CLIMA K+S/LSD
# Arquivo: src/plots.R
# Conteudo: Tema de publicacao, funcoes de grafico, gerador de figuras
# =============================================================================

# =============================================================================
# TEMA E PALETA — Ecological Economics (Elsevier)
# =============================================================================

# Labels curtos para legendas (evita truncamento)
SCN_LABELS <- c(
  "Baseline"             = "Baseline",
  "High climate damage"  = "High damage",
  "Low climate damage"   = "Low damage"
)

CLR <- c(
  "Baseline"             = "#1f3d6b",   # azul escuro
  "High climate damage"  = "#b5172a",   # vermelho (dano intenso)
  "Low climate damage"   = "#457b9d"    # azul claro (dano atenuado)
)
LTY <- c(
  "Baseline"             = "solid",
  "High climate damage"  = "dashed",
  "Low climate damage"   = "dotted"
)
LWD <- 0.55   # linhas para publicacao (aumentado de 0.45)

# Funcao de suavizacao (media movel centrada)
smooth_ma <- function(x, k = 12) {
  n <- length(x)
  if (n < k) return(x)
  f <- stats::filter(x, rep(1/k, k), sides = 2)
  # preencher bordas com valores originais
  f[is.na(f)] <- x[is.na(f)]
  as.numeric(f)
}

# Dimensoes para Word A4 (area util ~16 cm com margens 2.54 cm)
# Anteriormente: 17.4 cm (Ecological Economics 2-col) — agora ajustado para Word
W2COL <- 16.0 / 2.54   # ~6.30 polegadas — largura total da area de texto Word A4
W1COL <-  8.0 / 2.54   # ~3.15 polegadas — meia coluna

theme_ee <- function(base_size = 9) {
  theme_minimal(base_size = base_size, base_family = "sans") %+replace%
    theme(
      plot.background    = element_rect(fill = "white", color = NA),
      panel.background   = element_rect(fill = "white", color = NA),
      plot.title         = element_text(size = base_size, face = "bold",
                                        color = "#111111", hjust = 0,
                                        lineheight = 1.0,
                                        margin = margin(b = 3)),
      axis.title         = element_text(size = base_size - 0.5, color = "#333333"),
      axis.title.x       = element_text(margin = margin(t = 3)),
      axis.title.y       = element_text(margin = margin(r = 4), angle = 90),
      axis.text          = element_text(size = base_size - 1, color = "#444444"),
      panel.grid.major.y = element_line(color = "#e5e5e5", linewidth = 0.25),
      panel.grid.major.x = element_blank(),
      panel.grid.minor   = element_blank(),
      axis.line.x        = element_line(color = "#555555", linewidth = 0.35),
      axis.ticks.x       = element_line(color = "#555555", linewidth = 0.3),
      axis.ticks.length  = unit(2, "pt"),
      legend.position    = "bottom",
      legend.direction   = "horizontal",
      legend.box         = "vertical",
      legend.box.just    = "center",
      legend.title       = element_blank(),
      legend.text        = element_text(size = base_size - 0.9),
      legend.key.width   = unit(0.8, "cm"),
      legend.key.height  = unit(0.22, "cm"),
      legend.spacing.x   = unit(0.08, "cm"),
      legend.spacing.y   = unit(0.02, "cm"),
      legend.margin      = margin(t = 2, b = 4, l = 0, r = 0),
      legend.box.margin  = margin(t = 0, b = 0, l = 0, r = 0),
      legend.box.spacing = unit(0.05, "cm"),
      strip.background   = element_rect(fill = "#f2f2f2", color = NA),
      strip.text         = element_text(face = "bold", size = base_size - 0.5),
      plot.margin        = margin(5, 8, 8, 5)
    )
}

ann_theme <- theme(
  plot.title    = element_text(size = 9.5, face = "bold", hjust = 0),
  plot.subtitle = element_text(size = 8.0, color = "#555555", hjust = 0,
                               margin = margin(b = 4))
)

legend_one_row <- function(order = 1) {
  guide_legend(nrow = 1, byrow = TRUE, title = NULL, order = order)
}

legend_two_rows <- function(order = 1) {
  guide_legend(nrow = 2, byrow = TRUE, title = NULL, order = order)
}

threshold_label_params <- function(values, threshold) {
  xr <- range(values, na.rm = TRUE, finite = TRUE)
  if (!all(is.finite(xr))) {
    xr <- c(threshold - 1, threshold + 1)
  }
  span <- diff(xr)
  if (!is.finite(span) || span <= 0) {
    span <- max(abs(threshold), 1) * 0.2
  }

  near_right <- threshold >= (xr[1] + 0.72 * span)
  list(
    x = if (near_right) threshold - 0.02 * span else threshold + 0.02 * span,
    hjust = if (near_right) 1 else 0
  )
}

# Tema para paineis individuais dentro de composicoes patchwork.
# A legenda eh coletada via plot_layout(guides = "collect") + theme(legend.position = "bottom")
# aplicado ao patchwork final, nao ao painel individual.
# Isso evita legendas duplicadas e garante uma unica legenda na base.

# =============================================================================
# FUNCOES AUXILIARES DE GRAFICO
# =============================================================================

#' Grafico de linha padrao (deterministico)
#' @param smooth_k janela de suavizacao MA (0 = sem suavizacao)
#' @param annual se TRUE, agrega a medias anuais antes de plotar
lp <- function(data, var, ylab, title,
               scns = c("Baseline", "High climate damage", "Low climate damage"),
               xvar = "year", smooth_k = 0, annual = FALSE) {
  df <- data |> filter(scenario %in% scns)
  if (annual) {
    df <- df |>
      mutate(.yr = floor(.data[[xvar]])) |>
      group_by(scenario, .yr) |>
      summarise(across(all_of(var), mean, .names = var), .groups = "drop") |>
      rename(!!xvar := .yr)
  } else if (smooth_k > 0) {
    df <- df |>
      group_by(scenario) |>
      mutate(across(all_of(var), ~ smooth_ma(.x, smooth_k))) |>
      ungroup()
  }
  ggplot(df, aes(.data[[xvar]], .data[[var]],
                 color = scenario, linetype = scenario)) +
    geom_line(linewidth = LWD, lineend = "round") +
    scale_color_manual(values = CLR[scns], labels = SCN_LABELS[scns], breaks = scns) +
    scale_linetype_manual(values = LTY[scns], labels = SCN_LABELS[scns], breaks = scns) +
    scale_x_continuous(breaks = pretty_breaks(6),
                       expand = expansion(mult = c(0.01, 0.02))) +
    scale_y_continuous(labels = label_number()) +
    labs(title = title, y = ylab, x = NULL) +
    theme_ee() +
    guides(color    = legend_one_row(1),
           linetype = legend_one_row(1))
}

#' Fan chart: mediana + bandas de incerteza MC
#' @param mc_stats data.frame de mc_summary_var() com colunas q05, q25, q50, q75, q95
#' @param fill_color cor de preenchimento
fan_chart <- function(mc_stats, ylab, title, fill_color = "#1f3d6b",
                      det_line = NULL, det_color = "#c05b00") {
  p <- ggplot(mc_stats, aes(x = year)) +
    geom_ribbon(aes(ymin = q05, ymax = q95), fill = fill_color, alpha = 0.12) +
    geom_ribbon(aes(ymin = q25, ymax = q75), fill = fill_color, alpha = 0.25) +
    geom_line(aes(y = q50), color = fill_color, linewidth = 0.5) +
    scale_x_continuous(breaks = pretty_breaks(6),
                       expand = expansion(mult = c(0.01, 0.02))) +
    scale_y_continuous(labels = label_number()) +
    labs(title = title, y = ylab, x = "Year") +
    theme_ee()

  if (!is.null(det_line)) {
    p <- p + geom_line(data = det_line, aes(x = year, y = value),
                       color = det_color, linewidth = 0.35, linetype = "dashed")
  }
  p
}

#' Densidade no periodo terminal
#' @param mc_result resultado de run_monte_carlo()
#' @param varname nome da variavel
#' @param title titulo do grafico
density_endpoint <- function(mc_result, varname, title, xlab = varname,
                             fill_color = "#1f3d6b",
                             threshold = NULL, thresh_label = NULL) {
  mat  <- mc_extract(mc_result, varname)
  vals <- mat[mc_result$Tsim, ]
  df   <- data.frame(x = vals)

  p <- ggplot(df, aes(x = x)) +
    geom_histogram(aes(y = after_stat(density)), bins = 30,
                   fill = fill_color, alpha = 0.35, color = "white", linewidth = 0.2) +
    geom_density(color = fill_color, linewidth = 0.5) +
    geom_vline(xintercept = mean(vals), linetype = "dashed",
               color = "#333333", linewidth = 0.35) +
    labs(title = title, x = xlab, y = "Density") +
    theme_ee()

  if (!is.null(threshold)) {
    lab <- threshold_label_params(vals, threshold)
    p <- p + geom_vline(xintercept = threshold, linetype = "dotted",
                        color = "#e63946", linewidth = 0.4)
    if (!is.null(thresh_label)) {
      p <- p + annotate("text", x = lab$x, y = Inf, label = thresh_label,
                        hjust = lab$hjust, vjust = 1.5, size = 2.8, color = "#e63946")
    }
  }
  p
}

#' Grafico de convergencia MC (running mean)
plot_convergence <- function(conv_df, title, ylab = "Running mean") {
  ggplot(conv_df, aes(x = n_runs)) +
    geom_line(aes(y = running_mean), color = "#1f3d6b", linewidth = 0.4) +
    geom_ribbon(aes(ymin = running_mean - 1.96 * running_sd / sqrt(n_runs),
                    ymax = running_mean + 1.96 * running_sd / sqrt(n_runs)),
                fill = "#1f3d6b", alpha = 0.12) +
    labs(title = title, x = "Number of MC runs", y = ylab) +
    theme_ee()
}

#' Grafico de probabilidade de excedencia
plot_threshold <- function(prob_df, title, ylab = "Probability", annual = TRUE) {
  df <- prob_df
  if (annual) {
    df <- df |>
      mutate(.yr = floor(year)) |>
      group_by(.yr) |>
      summarise(prob = mean(prob), .groups = "drop") |>
      rename(year = .yr)
  }
  ggplot(df, aes(x = year, y = prob)) +
    geom_line(color = "#b5172a", linewidth = 0.4) +
    geom_hline(yintercept = 0.5, linetype = "dashed", color = "#999999",
               linewidth = 0.3) +
    scale_y_continuous(limits = c(0, 1), labels = label_percent()) +
    scale_x_continuous(breaks = pretty_breaks(6)) +
    labs(title = title, x = "Year", y = ylab) +
    theme_ee()
}

#' Fan chart comparativo: multiplos cenarios MC
fan_chart_compare <- function(mc_stats_list, varname, ylab, title, annual = TRUE) {
  scn_names <- names(mc_stats_list)
  df_list <- lapply(scn_names, function(nm) {
    st <- mc_stats_list[[nm]][[varname]]
    st$scenario <- nm
    st
  })
  df <- do.call(rbind, df_list)

  # Agregar a medias anuais para suavizar
  if (annual) {
    qcols <- c("q05", "q25", "q50", "q75", "q95", "mean", "sd")
    qcols <- intersect(qcols, names(df))
    df <- df |>
      mutate(.yr = floor(year)) |>
      group_by(scenario, .yr) |>
      summarise(across(all_of(qcols), mean), .groups = "drop") |>
      rename(year = .yr)
  }

  ggplot(df, aes(x = year, fill = scenario, color = scenario)) +
    geom_ribbon(aes(ymin = q05, ymax = q95), alpha = 0.08, color = NA) +
    geom_ribbon(aes(ymin = q25, ymax = q75), alpha = 0.18, color = NA) +
    geom_line(aes(y = q50), linewidth = 0.45) +
    scale_fill_manual(values = CLR[scn_names], labels = SCN_LABELS[scn_names]) +
    scale_color_manual(values = CLR[scn_names], labels = SCN_LABELS[scn_names]) +
    scale_x_continuous(breaks = pretty_breaks(6),
                       expand = expansion(mult = c(0.01, 0.02))) +
    scale_y_continuous(labels = label_number()) +
    labs(title = title, y = ylab, x = NULL) +
    theme_ee() +
    guides(fill  = legend_one_row(1),
           color = legend_one_row(1))
}

# =============================================================================
# GERADORES DE FIGURAS COMPOSTAS
# =============================================================================

#' Fig 1: Dinamica macroeconomica (deterministico)
make_fig1 <- function(res_all) {
  ALL3 <- c("Baseline", "High climate damage", "Low climate damage")
  p1a <- lp(res_all, "ybp",  "Growth rate",  "(a) BOP-constrained growth",   scns = ALL3, annual = TRUE)
  p1b <- lp(res_all, "ye",   "Growth rate",  "(b) Effective growth",          scns = ALL3, annual = TRUE)
  p1c <- lp(res_all, "yd",   "Growth rate",  "(c) Domestic demand growth",    scns = ALL3, annual = TRUE)
  p1d <- lp(res_all, "embi", "Index",        "(d) Sovereign risk (EMBI)",     scns = ALL3, annual = TRUE)
  p1e <- lp(res_all, "eps",  "Elasticity",   "(e) Export income elasticity",  scns = ALL3, annual = TRUE)
  p1f <- lp(res_all, "pi",   "Elasticity",   "(f) Import income elasticity",  scns = ALL3, annual = TRUE)

  (p1a | p1b) / (p1c | p1d) / (p1e | p1f) +
    plot_layout(guides = "collect") & theme_ee()
}

#' Fig 2: Mudanca estrutural verde (deterministico)
make_fig2 <- function(res_all) {
  ALL3 <- c("Baseline", "High climate damage", "Low climate damage")
  p2a <- lp(res_all, "theta", "Share (0-1)",  "(a) Green export share",       scns = ALL3, annual = TRUE)
  p2b <- lp(res_all, "vi",    "Share (0-1)",  "(b) Traditional import share", scns = ALL3, annual = TRUE)
  p2c <- lp(res_all, "rdg",   "Growth rate",  "(c) Green R&D growth",        scns = ALL3, annual = TRUE)
  p2d <- lp(res_all, "gn",    "Growth rate",  "(d) Domestic emission growth", scns = ALL3, annual = TRUE)

  (p2a | p2b) / (p2c | p2d) +
    plot_layout(guides = "collect") & theme_ee()
}

#' Fig 3: Dinamica climatica (deterministico)
make_fig3 <- function(res_all) {
  ALL3 <- c("Baseline", "High climate damage", "Low climate damage")
  p3a <- lp(res_all, "M_co2",      "CO2 (ppm)",        "(a) Atmospheric CO2",       scns = ALL3)
  p3b <- lp(res_all, "T_atm",      "Anomaly (degC)",   "(b) Surface temperature",   scns = ALL3)
  p3c <- lp(res_all, "D_phys",     "Damage (index)",   "(c) Physical damage (D)",   scns = ALL3, annual = TRUE)
  p3d <- lp(res_all, "Omega_clim", "Efficiency (0-1)", "(d) Productivity factor",   scns = ALL3, annual = TRUE)

  (p3a | p3b) / (p3c | p3d) +
    plot_layout(guides = "collect") & theme_ee()
}

#' Fig 4: Emissoes e ciclo de carbono (deterministico)
make_fig4 <- function(res_all, res_baseline) {
  ALL3 <- c("Baseline", "High climate damage", "Low climate damage")
  p4a <- lp(res_all, "N_world",   "GtCO2/yr", "(a) Global emissions")
  p4b <- lp(res_all, "N_dev",     "GtCO2/yr", "(b) Domestic emissions", scns = ALL3)
  p4c <- lp(res_all, "share_dev", "Share",     "(c) Domestic share",     scns = ALL3, annual = TRUE)

  df_carb <- res_baseline |>
    select(year, Ca, Cm, Cb, Cs) |>
    pivot_longer(-year, names_to = "Pool", values_to = "GtC") |>
    mutate(Pool = recode(Pool,
      Ca = "Atmosphere", Cm = "Ocean (mixed)", Cb = "Biomass", Cs = "Soil"))

  carb_clr <- c(Atmosphere = "#1f3d6b", `Ocean (mixed)` = "#457b9d",
                Biomass = "#2d6a4f", Soil = "#a07840")

  p4d <- ggplot(df_carb, aes(year, GtC, color = Pool)) +
    geom_line(linewidth = LWD) +
    scale_color_manual(values = carb_clr) +
    scale_x_continuous(breaks = pretty_breaks(6)) +
    labs(title = "(d) Carbon cycle stocks (baseline)", y = "GtC", x = "Year") +
    theme_ee() +
    guides(color = legend_two_rows(1)) +
    theme(legend.position = "bottom",
          legend.margin = margin(t = 2, b = 2))

  # p4d tem escala de cor propria (4 pools), nao coletar com cenarios
  # Manter legenda individual em p4d para evitar conflito
  (p4a | p4b) / (p4c | p4d) +
    plot_layout(guides = "collect") & theme_ee()
}

#' Fig MC1: Fan charts Monte Carlo — variaveis macro
make_fig_mc_macro <- function(mc_stats_list, N_mc = NA) {
  vars <- c("ye", "ybp", "embi", "eps")
  ylabs <- c("Growth rate", "Growth rate", "Index", "Elasticity")
  titles <- c("(a) Effective growth", "(b) BOP-constrained growth",
              "(c) EMBI", "(d) Export elasticity")

  plots <- lapply(seq_along(vars), function(j) {
    fan_chart_compare(mc_stats_list, vars[j], ylabs[j], titles[j])
  })

  (plots[[1]] | plots[[2]]) / (plots[[3]] | plots[[4]]) +
    plot_layout(guides = "collect") & theme_ee()
}

#' Fig MC2: Fan charts Monte Carlo — variaveis climaticas
make_fig_mc_climate <- function(mc_stats_list, N_mc = NA) {
  vars <- c("T_atm", "M_co2", "D_phys", "Omega_clim")
  ylabs <- c("Anomaly (degC)", "CO2 (ppm)", "Damage index", "Efficiency (0-1)")
  titles <- c("(a) Surface temperature", "(b) Atmospheric CO2",
              "(c) Physical damage", "(d) Productivity factor")

  plots <- lapply(seq_along(vars), function(j) {
    fan_chart_compare(mc_stats_list, vars[j], ylabs[j], titles[j])
  })

  (plots[[1]] | plots[[2]]) / (plots[[3]] | plots[[4]]) +
    plot_layout(guides = "collect") & theme_ee()
}

#' Fig MC3: Densidades terminais
make_fig_mc_density <- function(mc_baseline, mc_alt) {
  p1 <- density_endpoint(mc_baseline, "T_atm",
                         "(a) Temperature at horizon (Baseline)",
                         xlab = expression(Delta*"T ("*degree*"C)"),
                         threshold = 2.0, thresh_label = "2.0 C target")
  p2 <- density_endpoint(mc_alt, "T_atm",
                         "(b) Temperature at horizon (High climate damage)",
                         xlab = expression(Delta*"T ("*degree*"C)"),
                         fill_color = "#c05b00",
                         threshold = 2.0, thresh_label = "2.0 C target")
  p3 <- density_endpoint(mc_baseline, "ye",
                         "(c) Effective growth at horizon (Baseline)",
                         xlab = "Growth rate")
  p4 <- density_endpoint(mc_alt, "ye",
                         "(d) Effective growth at horizon (High climate damage)",
                         xlab = "Growth rate", fill_color = "#c05b00")

  (p1 | p2) / (p3 | p4) +
    plot_layout(guides = "collect") & theme_ee()
}

#' Fig MC4: Convergencia e probabilidades de excedencia
make_fig_mc_diagnostics <- function(mc_baseline) {
  conv_T <- mc_convergence(mc_baseline, "T_atm")
  conv_Y <- mc_convergence(mc_baseline, "ye")
  prob_2C <- mc_threshold_prob(mc_baseline, "T_atm", threshold = 2.0)
  prob_neg <- mc_threshold_prob(mc_baseline, "ye", threshold = 0, above = FALSE)

  p1 <- plot_convergence(conv_T, "(a) Convergence: terminal temperature")
  p2 <- plot_convergence(conv_Y, "(b) Convergence: terminal growth rate")
  p3 <- plot_threshold(prob_2C, "(c) P(T > 2.0 C) over time")
  p4 <- plot_threshold(prob_neg, "(d) P(growth < 0) over time")

  (p1 | p2) / (p3 | p4) +
    plot_layout(guides = "collect") & theme_ee()
}

# =============================================================================
# FIGURA ADICIONAL: Consistencia ye = min(ybp, yd) e artefato de Jensen
# =============================================================================

#' Fig A1: Demonstra que ye = min(ybp, yd) periodo a periodo
#' e que a agregacao anual pode criar aparencia de inconsistencia
make_fig_jensen <- function(res_baseline) {
  df <- res_baseline |>
    select(year, ye, ybp, yd) |>
    pivot_longer(c(ye, ybp, yd), names_to = "Variable", values_to = "Rate") |>
    mutate(Variable = factor(Variable,
      levels = c("ybp", "yd", "ye"),
      labels = c("y[bp]~~(BOP)", "y[d]~~(demand)", "y[e]==min(y[bp],y[d])")))

  clr3 <- c("y[bp]~~(BOP)" = "#1f3d6b",
            "y[d]~~(demand)" = "#2d6a4f",
            "y[e]==min(y[bp],y[d])" = "#c05b00")

  # (a) Frequencia mensal — mostra ye colado no min
  p_month <- ggplot(df, aes(year, Rate, color = Variable)) +
    geom_line(linewidth = 0.25, alpha = 0.7) +
    geom_hline(yintercept = 0, color = "#bbbbbb", linewidth = 0.25) +
    scale_color_manual(values = clr3, labels = scales::parse_format()) +
    scale_x_continuous(breaks = pretty_breaks(6)) +
    scale_y_continuous(labels = label_number()) +
    labs(title = "(a) Monthly frequency: y_e = min(y_bp, y_d) holds exactly",
         y = "Growth rate", x = "Year") +
    theme_ee() +
    theme(legend.position = "bottom") +
      guides(color = legend_one_row(1))

  # (b) Medias anuais — mostra o artefato de Jensen
  df_ann <- res_baseline |>
    mutate(yr = floor(year)) |>
    group_by(yr) |>
    summarise(ye = mean(ye), ybp = mean(ybp), yd = mean(yd), .groups = "drop") |>
    pivot_longer(c(ye, ybp, yd), names_to = "Variable", values_to = "Rate") |>
    mutate(Variable = factor(Variable,
      levels = c("ybp", "yd", "ye"),
      labels = c("mean(y[bp])", "mean(y[d])", "mean(y[e])")))

  clr3b <- c("mean(y[bp])" = "#1f3d6b",
             "mean(y[d])" = "#2d6a4f",
             "mean(y[e])" = "#c05b00")

  p_annual <- ggplot(df_ann, aes(yr, Rate, color = Variable)) +
    geom_line(linewidth = LWD) +
    geom_point(size = 0.8) +
    geom_hline(yintercept = 0, color = "#bbbbbb", linewidth = 0.25) +
    scale_color_manual(values = clr3b, labels = scales::parse_format()) +
    scale_x_continuous(breaks = pretty_breaks(6)) +
    scale_y_continuous(labels = label_number()) +
    labs(title = "(b) Annual averages: mean(min) \u2264 min(mean)  [Jensen\u2019s inequality]",
         y = "Growth rate (annual mean)", x = "Year") +
    theme_ee() +
    theme(legend.position = "bottom") +
      guides(color = legend_one_row(1))

  p_month / p_annual +
    plot_layout(guides = "collect") &
    theme_ee() &
    theme(legend.box = "vertical",
          legend.margin = margin(t = 4, b = 4))
}


# =============================================================================
# NOVAS FIGURAS — Padrao IAM (Ecological Economics / DSK conventions)
# Referencia: Lamperti et al. (2018, Ecol.Econ. 150:315-339)
#             Lamperti & Roventini (2022, EJEEP 19(3):357-382)
#             Reissl et al. (2024, DSK-SFC SSRN 4766122)
# =============================================================================

# ---- Fig MC3 (REVISED): Violin + box plots terminais side-by-side ----

make_fig_mc_violin <- function(mc_list) {
  ALL3 <- c("Baseline", "High climate damage", "Low climate damage")
  extract_terminal <- function(mc_res, varname) {
    mat <- mc_extract(mc_res, varname)
    mat[mc_res$Tsim, ]
  }

  vars   <- c("ye", "OSIN", "embi", "D_phys", "Omega_clim", "eps")
  labels <- c("Effective growth", "Original sin (OSIN)",
              "EMBI (sovereign risk)", "Physical damage",
              "Productivity (Omega)", "Export elasticity")

  df_list <- list()
  for (j in seq_along(vars)) {
    scn_dfs <- lapply(names(mc_list), function(nm) {
      vals <- extract_terminal(mc_list[[nm]], vars[j])
      data.frame(Variable = labels[j], Scenario = nm, Value = vals)
    })
    df_list[[j]] <- do.call(rbind, scn_dfs)
  }
  df <- do.call(rbind, df_list)
  df$Variable <- factor(df$Variable, levels = labels)
  df$Scenario <- factor(df$Scenario, levels = ALL3)

  ggplot(df, aes(x = Scenario, y = Value, fill = Scenario)) +
    geom_violin(alpha = 0.35, linewidth = 0.3, color = NA, scale = "width") +
    geom_boxplot(width = 0.18, outlier.size = 0.4, outlier.alpha = 0.3,
                 linewidth = 0.3, color = "#333333", fill = "white", alpha = 0.7) +
    stat_summary(fun = mean, geom = "point", shape = 18, size = 1.8,
                 color = "#333333") +
    facet_wrap(~ Variable, scales = "free_y", ncol = 3) +
    scale_fill_manual(values = CLR[ALL3], labels = SCN_LABELS[ALL3]) +
    labs(y = NULL, x = NULL) +
    theme_ee() +
    theme(axis.text.x = element_blank(),
          axis.ticks.x = element_blank(),
          strip.text = element_text(size = 8))
}

# ---- Fig 5 NEW: Climate trap scatter plot (Phase diagram) ----

make_fig_climate_trap <- function(mc_list) {
  ALL3 <- c("Baseline", "High climate damage", "Low climate damage")
  extract_scatter <- function(mc_res, label) {
    Tsim <- mc_res$Tsim
    d_phys <- mc_extract(mc_res, "D_phys")[Tsim, ]
    embi   <- mc_extract(mc_res, "embi")[Tsim, ]
    ye     <- mc_extract(mc_res, "ye")[Tsim, ]
    data.frame(D_phys = d_phys, EMBI = embi, ye = ye, Scenario = label)
  }

  df <- do.call(rbind, lapply(names(mc_list), function(nm) {
    extract_scatter(mc_list[[nm]], nm)
  }))
  df$Scenario <- factor(df$Scenario, levels = ALL3)

  p1 <- ggplot(df, aes(x = D_phys, y = EMBI, color = Scenario)) +
    geom_point(alpha = 0.20, size = 0.6) +
    geom_smooth(method = "lm", se = TRUE, linewidth = 0.5, alpha = 0.15) +
    scale_color_manual(values = CLR[ALL3], labels = SCN_LABELS[ALL3]) +
    labs(title = "(a) Climate damage vs. sovereign risk",
         x = "Physical damage (D)", y = "EMBI") +
    theme_ee()

  p2 <- ggplot(df, aes(x = EMBI, y = ye, color = Scenario)) +
    geom_point(alpha = 0.20, size = 0.6) +
    geom_smooth(method = "lm", se = TRUE, linewidth = 0.5, alpha = 0.15) +
    scale_color_manual(values = CLR[ALL3], labels = SCN_LABELS[ALL3]) +
    labs(title = "(b) Sovereign risk vs. effective growth",
         x = "EMBI", y = "Effective growth rate") +
    theme_ee()

  p3 <- ggplot(df, aes(x = D_phys, y = ye, color = Scenario)) +
    geom_point(alpha = 0.20, size = 0.6) +
    geom_smooth(method = "lm", se = TRUE, linewidth = 0.5, alpha = 0.15) +
    scale_color_manual(values = CLR[ALL3], labels = SCN_LABELS[ALL3]) +
    labs(title = "(c) Climate damage vs. effective growth",
         x = "Physical damage (D)", y = "Effective growth rate") +
    theme_ee()

  # Correlacoes para os 3 cenarios
  cor_vals <- lapply(ALL3, function(nm) {
    sub <- df[df$Scenario == nm, ]
    c(cor(sub$D_phys, sub$EMBI, use = "complete.obs"),
      cor(sub$EMBI, sub$ye, use = "complete.obs"),
      cor(sub$D_phys, sub$ye, use = "complete.obs"))
  })
  names(cor_vals) <- c("BL", "HD", "LD")

  p4 <- ggplot() +
    annotate("text", x = 0.5, y = 0.92, size = 2.8, hjust = 0.5, fontface = "bold",
             label = "(d) Terminal correlations") +
    annotate("text", x = 0.5, y = 0.80, size = 2.3, hjust = 0.5, fontface = "bold",
             label = "               Baseline  High dam.  Low dam.") +
    annotate("text", x = 0.5, y = 0.67, size = 2.3, hjust = 0.5,
             label = paste0("D vs EMBI:  ",
               round(cor_vals$BL[1], 3), "    ",
               round(cor_vals$HD[1], 3), "    ",
               round(cor_vals$LD[1], 3))) +
    annotate("text", x = 0.5, y = 0.54, size = 2.3, hjust = 0.5,
             label = paste0("EMBI vs ye: ",
               round(cor_vals$BL[2], 3), "    ",
               round(cor_vals$HD[2], 3), "    ",
               round(cor_vals$LD[2], 3))) +
    annotate("text", x = 0.5, y = 0.41, size = 2.3, hjust = 0.5,
             label = paste0("D vs ye:    ",
               round(cor_vals$BL[3], 3), "    ",
               round(cor_vals$HD[3], 3), "    ",
               round(cor_vals$LD[3], 3))) +
    xlim(0, 1) + ylim(0, 1) +
    theme_void()

  (p1 | p2) / (p3 | p4) +
    plot_layout(guides = "collect") & theme_ee()
}

# ---- Fig 6 NEW: Cumulative policy differential ----

make_fig_policy_diff <- function(mc_stats_list) {
  ALL3 <- c("Baseline", "High climate damage", "Low climate damage")
  vars   <- c("ye", "OSIN", "embi", "pi", "Omega_clim", "eps")
  labels <- c("(a) Eff. growth diff.", "(b) Original sin diff.",
              "(c) EMBI diff.", "(d) Import elast. diff.",
              "(e) Omega diff.", "(f) Export elast. diff.")
  ylabs  <- c("Delta ye", "Delta OSIN", "Delta EMBI",
              "Delta pi", "Delta Omega", "Delta epsilon")

  # Cores por cenario de comparacao (vs Baseline)
  diff_clr <- c("High damage" = "#b5172a", "Low damage" = "#457b9d")
  diff_lty <- c("High damage" = "solid",   "Low damage" = "dashed")

  plots <- lapply(seq_along(vars), function(j) {
    bl_s <- mc_stats_list[["Baseline"]][[vars[j]]]

    df_list <- lapply(ALL3[-1], function(nm) {
      sc_s <- mc_stats_list[[nm]][[vars[j]]]
      short <- SCN_LABELS[nm]
      data.frame(
        year     = bl_s$year,
        diff_q50 = sc_s$q50 - bl_s$q50,
        diff_q25 = sc_s$q25 - bl_s$q25,
        diff_q75 = sc_s$q75 - bl_s$q75,
        diff_q05 = sc_s$q05 - bl_s$q05,
        diff_q95 = sc_s$q95 - bl_s$q95,
        Scenario = short
      )
    })
    df <- do.call(rbind, df_list)

    df <- df |>
      mutate(.yr = floor(year)) |>
      group_by(Scenario, .yr) |>
      summarise(across(starts_with("diff"), mean), .groups = "drop") |>
      rename(year = .yr)
    df$Scenario <- factor(df$Scenario, levels = c("High damage", "Low damage"))

    ggplot(df, aes(x = year, fill = Scenario, color = Scenario)) +
      geom_hline(yintercept = 0, color = "#bbbbbb", linewidth = 0.3) +
      geom_ribbon(aes(ymin = diff_q05, ymax = diff_q95), alpha = 0.08, color = NA) +
      geom_ribbon(aes(ymin = diff_q25, ymax = diff_q75), alpha = 0.18, color = NA) +
      geom_line(aes(y = diff_q50), linewidth = 0.45) +
      scale_fill_manual(values = diff_clr) +
      scale_color_manual(values = diff_clr) +
      scale_x_continuous(breaks = pretty_breaks(5)) +
      scale_y_continuous(labels = label_number()) +
      labs(title = labels[j], y = ylabs[j], x = NULL) +
      theme_ee() +
      guides(fill  = legend_one_row(1),
             color = legend_one_row(1))
  })

  (plots[[1]] | plots[[2]] | plots[[3]]) /
  (plots[[4]] | plots[[5]] | plots[[6]]) +
    plot_layout(guides = "collect") & theme_ee()
}

# ---- Fig MC4 NEW: Threshold exceedance comparison ----

make_fig_threshold_compare <- function(mc_list) {
  ALL3 <- c("Baseline", "High climate damage", "Low climate damage")

  # Calcular probabilidades para cada cenario e variavel
  thresh_specs <- list(
    list(var = "T_atm",      th = 2.0,  above = TRUE,  title = "(a) P(T > 2.0 \u00B0C)"),
    list(var = "ye",         th = 0,    above = FALSE, title = "(b) P(growth < 0)"),
    list(var = "embi",       th = 0.10, above = TRUE,  title = "(c) P(EMBI > 0.10)"),
    list(var = "Omega_clim", th = 0.95, above = FALSE, title = "(d) P(Omega < 0.95)")
  )

  make_prob_panel <- function(spec) {
    ann <- function(d, scn) {
      d |> mutate(.yr = floor(year)) |>
        group_by(.yr) |> summarise(prob = mean(prob), .groups = "drop") |>
        rename(year = .yr) |> mutate(Scenario = scn)
    }
    df_list <- lapply(names(mc_list), function(nm) {
      prob <- mc_threshold_prob(mc_list[[nm]], spec$var,
                                threshold = spec$th, above = spec$above)
      ann(prob, nm)
    })
    df <- do.call(rbind, df_list)
    df$Scenario <- factor(df$Scenario, levels = ALL3)

    ggplot(df, aes(x = year, y = prob, color = Scenario, linetype = Scenario)) +
      geom_line(linewidth = 0.45) +
      geom_hline(yintercept = 0.5, linetype = "dotted", color = "#999999",
                 linewidth = 0.25) +
      scale_color_manual(values = CLR[ALL3], labels = SCN_LABELS[ALL3]) +
      scale_linetype_manual(values = LTY[ALL3], labels = SCN_LABELS[ALL3]) +
      scale_y_continuous(limits = c(0, 1), labels = label_percent()) +
      scale_x_continuous(breaks = pretty_breaks(5)) +
      labs(title = spec$title, y = "Probability", x = "Year") +
      theme_ee() +
      guides(color = legend_one_row(1),
             linetype = legend_one_row(1))
  }

  plots <- lapply(thresh_specs, make_prob_panel)

  (plots[[1]] | plots[[2]]) / (plots[[3]] | plots[[4]]) +
    plot_layout(guides = "collect") & theme_ee()
}

# ---- Fig MC5 NEW: Overlay density at terminal period ----

make_fig_mc_density_overlay <- function(mc_list) {
  ALL3 <- c("Baseline", "High climate damage", "Low climate damage")
  extract_terminal <- function(mc_res, varname) {
    mat <- mc_extract(mc_res, varname)
    mat[mc_res$Tsim, ]
  }

  vars   <- c("ye", "T_atm", "embi", "eps")
  labels <- c("(a) Effective growth", "(b) Temperature (\u00B0C)",
              "(c) EMBI", "(d) Export elasticity")
  xlabs  <- c("Growth rate", expression(Delta*"T (\u00B0C)"), "Index", "Elasticity")
  thresholds <- c(0, 2.0, 0.1, NA)
  thresh_labels <- c("zero growth", "2\u00B0C target", "high risk", NA)

  plots <- lapply(seq_along(vars), function(j) {
    df_list <- lapply(names(mc_list), function(nm) {
      vals <- extract_terminal(mc_list[[nm]], vars[j])
      data.frame(Value = vals, Scenario = nm)
    })
    df <- do.call(rbind, df_list)
    df$Scenario <- factor(df$Scenario, levels = ALL3)

    p <- ggplot(df, aes(x = Value, fill = Scenario, color = Scenario)) +
      geom_density(alpha = 0.20, linewidth = 0.4) +
      scale_fill_manual(values = CLR[ALL3], labels = SCN_LABELS[ALL3]) +
      scale_color_manual(values = CLR[ALL3], labels = SCN_LABELS[ALL3]) +
      labs(title = labels[j], x = xlabs[[j]], y = "Density") +
      theme_ee()

    if (!is.na(thresholds[j])) {
      lab <- threshold_label_params(df$Value, thresholds[j])
      p <- p + geom_vline(xintercept = thresholds[j], linetype = "dotted",
                          color = "#e63946", linewidth = 0.35) +
        annotate("text", x = lab$x, y = Inf,
                 label = thresh_labels[j],
                 hjust = lab$hjust, vjust = 1.5, size = 2.5, color = "#e63946")
    }
    p
  })

  (plots[[1]] | plots[[2]]) / (plots[[3]] | plots[[4]]) +
    plot_layout(guides = "collect") & theme_ee()
}

# ---- Fig 7 NEW: Sensitivity tornado plot ----

make_fig_tornado <- function(mc_baseline, scn_alt, Tsim, start_year) {
  # Parametros de sensibilidade: simetricos em torno do Baseline (BL*0.5 a BL*2.0)
  params <- list(
    list(name = "d0",       low = 0.0,   high = 0.006,  label = "d0 (base damage)"),
    list(name = "d1_dam",   low = 0.25,  high = 1.0,    label = "d1 (damage sensitivity)"),
    list(name = "sigma_d",  low = 0.001, high = 0.004,  label = "sigma[d] (shock volatility)"),
    list(name = "phi4",     low = 0.25,  high = 1.00,   label = "phi4 (climate->EMBI)"),
    list(name = "sigma_z",  low = 0.05,  high = 0.20,   label = "sigma[z] (ext. uncertainty)"),
    list(name = "g_world_target", low = -0.002, high = 0.002, label = "g[target]^W")
  )

  base_ye <- mc_extract(mc_baseline, "ye")[mc_baseline$Tsim, ] |> mean()

  tornado_rows <- lapply(params, function(p) {
    scn_low  <- scn_alt;   scn_low[[p$name]]  <- p$low
    scn_high <- scn_alt;   scn_high[[p$name]] <- p$high

    res_low  <- simulate_model(scn_low,  Tsim = Tsim, start_year = start_year, seed = 42)
    res_high <- simulate_model(scn_high, Tsim = Tsim, start_year = start_year, seed = 42)

    ye_low  <- mean(tail(res_low$ye,  12))
    ye_high <- mean(tail(res_high$ye, 12))

    data.frame(
      Parameter = p$label,
      Low  = ye_low  - base_ye,
      High = ye_high - base_ye,
      stringsAsFactors = FALSE
    )
  })

  df <- do.call(rbind, tornado_rows)
  df$Range <- abs(df$High - df$Low)
  df <- df[order(df$Range), ]
  df$Parameter <- factor(df$Parameter, levels = df$Parameter)

  ggplot(df) +
    geom_segment(aes(y = Parameter, yend = Parameter, x = Low, xend = High),
                 linewidth = 5, color = "#1f3d6b", alpha = 0.6) +
    geom_point(aes(y = Parameter, x = Low),  size = 2, color = "#457b9d") +
    geom_point(aes(y = Parameter, x = High), size = 2, color = "#c05b00") +
    geom_vline(xintercept = 0, linetype = "dashed", color = "#999999",
               linewidth = 0.3) +
    scale_x_continuous(labels = label_number()) +
    labs(x = "Delta ye (deviation from baseline)", y = NULL) +
    theme_ee() +
    theme(axis.text.y = element_text(size = 8))
}

# ---- Fig A2 NEW: MC convergence comparison ----

make_fig_mc_convergence_compare <- function(mc_list) {
  ALL3 <- c("Baseline", "High climate damage", "Low climate damage")

  make_conv_panel <- function(varname, title) {
    df_list <- lapply(names(mc_list), function(nm) {
      conv <- mc_convergence(mc_list[[nm]], varname)
      conv$Scenario <- nm
      conv
    })
    df <- do.call(rbind, df_list)
    df$Scenario <- factor(df$Scenario, levels = ALL3)
    ggplot(df, aes(x = n_runs, y = running_mean, color = Scenario)) +
      geom_line(linewidth = 0.4) +
      scale_color_manual(values = CLR[ALL3], labels = SCN_LABELS[ALL3]) +
      labs(title = title, x = "Number of MC runs", y = "Running mean") +
      theme_ee()
  }

  p1 <- make_conv_panel("T_atm", "(a) Convergence: terminal temperature")
  p2 <- make_conv_panel("ye",    "(b) Convergence: terminal growth rate")

  (p1 | p2) +
    plot_layout(guides = "collect") & theme_ee()
}

# =============================================================================
# Fig 9 NEW: OSIN analysis panel (level + growth rate)
# Deterministico (3 cenarios) + MC fan charts (Baseline vs High damage)
# =============================================================================

make_fig_osin <- function(res_all, mc_stats_list) {
  ALL3 <- c("Baseline", "High climate damage", "Low climate damage")

  # (a) OSIN nivel deterministico
  p9a <- lp(res_all, "OSIN", "OSIN (ratio)", "(a) Original sin level",
            scns = ALL3, annual = TRUE)

  # (b) OSIN taxa de crescimento deterministico
  p9b <- lp(res_all, "osin", "Growth rate", "(b) Original sin growth rate",
            scns = ALL3, annual = TRUE, smooth_k = 12)

  # (c) OSIN fan chart MC
  p9c <- fan_chart_compare(mc_stats_list, "OSIN", "OSIN (ratio)",
                           "(c) OSIN: MC fan chart")

  # (d) osin growth fan chart MC
  p9d <- fan_chart_compare(mc_stats_list, "osin", "Growth rate",
                           "(d) OSIN growth: MC fan chart")

  # (e) ExDebtRes nivel deterministico (contexto)
  p9e <- lp(res_all, "ExDebtRes", "External debt (units)",
            "(e) External debt in foreign currency",
            scns = ALL3, annual = TRUE)

  # (f) InDebt/Y ratio deterministico
  p9f <- lp(res_all, "indebty_ratio", "Ratio",
            "(f) Domestic debt / GDP ratio",
            scns = ALL3, annual = TRUE)

  # Unificar legendas: remover linetype/fill dos paineis individuais de fan chart
  # para evitar legendas duplicadas quando coletadas pelo patchwork
  p9c <- p9c + guides(fill = "none", color = "none")
  p9d <- p9d + guides(fill = "none", color = "none")

  (p9a | p9b) / (p9c | p9d) / (p9e | p9f) +
    plot_layout(guides = "collect") &
    theme_ee() &
    theme(legend.position = "bottom",
          legend.box = "vertical",
          legend.box.just = "center",
          legend.margin = margin(t = 6, b = 6, l = 0, r = 0),
          plot.margin = margin(4, 8, 6, 4))
}

# =============================================================================
# Fig 10 NEW: Income elasticities differential panel
# Compara epsilon (export) vs pi (import) e suas diferencas
# =============================================================================

make_fig_elasticities <- function(res_all, mc_stats_list) {
  ALL3 <- c("Baseline", "High climate damage", "Low climate damage")

  # (a) Export income elasticity
  p10a <- lp(res_all, "eps", "Elasticity",
             "(a) Export income elasticity (epsilon)",
             scns = ALL3, annual = TRUE)

  # (b) Import income elasticity
  p10b <- lp(res_all, "pi", "Elasticity",
             "(b) Import income elasticity (pi)",
             scns = ALL3, annual = TRUE)

  # (c) Elasticity gap: epsilon - pi (deterministico)
  df_gap <- res_all |>
    mutate(elast_gap = eps - pi) |>
    filter(scenario %in% ALL3)

  df_gap_ann <- df_gap |>
    mutate(.yr = floor(year)) |>
    group_by(scenario, .yr) |>
    summarise(elast_gap = mean(elast_gap), .groups = "drop") |>
    rename(year = .yr)

  p10c <- ggplot(df_gap_ann, aes(x = year, y = elast_gap,
                                  color = scenario, linetype = scenario)) +
    geom_line(linewidth = LWD, lineend = "round") +
    geom_hline(yintercept = 0, color = "#bbbbbb", linewidth = 0.25) +
    scale_color_manual(values = CLR[ALL3], labels = SCN_LABELS[ALL3], breaks = ALL3) +
    scale_linetype_manual(values = LTY[ALL3], labels = SCN_LABELS[ALL3], breaks = ALL3) +
    scale_x_continuous(breaks = pretty_breaks(6),
                       expand = expansion(mult = c(0.01, 0.02))) +
    scale_y_continuous(labels = label_number()) +
    labs(title = "(c) Elasticity gap (epsilon - pi)",
         y = "Gap", x = "Year") +
    theme_ee() +
    guides(color = legend_one_row(1),
           linetype = legend_one_row(1))

  # (d) Elasticity gap MC fan chart
  # Construir gap a partir dos stats individuais
  scn_names <- names(mc_stats_list)
  df_gap_mc_list <- lapply(scn_names, function(nm) {
    eps_s <- mc_stats_list[[nm]][["eps"]]
    pi_s  <- mc_stats_list[[nm]][["pi"]]
    data.frame(
      year     = eps_s$year,
      scenario = nm,
      q05  = eps_s$q05  - pi_s$q95,
      q25  = eps_s$q25  - pi_s$q75,
      q50  = eps_s$q50  - pi_s$q50,
      q75  = eps_s$q75  - pi_s$q25,
      q95  = eps_s$q95  - pi_s$q05
    )
  })
  df_gap_mc <- do.call(rbind, df_gap_mc_list)

  # Agregar a medias anuais
  qcols <- c("q05", "q25", "q50", "q75", "q95")
  df_gap_mc <- df_gap_mc |>
    mutate(.yr = floor(year)) |>
    group_by(scenario, .yr) |>
    summarise(across(all_of(qcols), mean), .groups = "drop") |>
    rename(year = .yr)

  p10d <- ggplot(df_gap_mc, aes(x = year, fill = scenario, color = scenario)) +
    geom_hline(yintercept = 0, color = "#bbbbbb", linewidth = 0.25) +
    geom_ribbon(aes(ymin = q05, ymax = q95), alpha = 0.08, color = NA) +
    geom_ribbon(aes(ymin = q25, ymax = q75), alpha = 0.18, color = NA) +
    geom_line(aes(y = q50), linewidth = 0.45) +
    scale_fill_manual(values = CLR[scn_names], labels = SCN_LABELS[scn_names]) +
    scale_color_manual(values = CLR[scn_names], labels = SCN_LABELS[scn_names]) +
    scale_x_continuous(breaks = pretty_breaks(6),
                       expand = expansion(mult = c(0.01, 0.02))) +
    scale_y_continuous(labels = label_number()) +
    labs(title = "(d) Elasticity gap: MC fan chart",
         y = "epsilon - pi", x = "Year") +
    theme_ee() +
    guides(fill  = legend_one_row(1),
           color = legend_one_row(1))

  # (e) Export elasticity MC fan chart
  p10e <- fan_chart_compare(mc_stats_list, "eps", "Elasticity",
                            "(e) Export elasticity: MC fan chart")

  # (f) Import elasticity MC fan chart
  p10f <- fan_chart_compare(mc_stats_list, "pi", "Elasticity",
                            "(f) Import elasticity: MC fan chart")

  # Unificar legendas: remover fill dos paineis fan chart para evitar
  # legendas duplicadas (lp gera color+linetype, fan gera color+fill)
  p10d <- p10d + guides(fill = "none", color = "none")
  p10e <- p10e + guides(fill = "none", color = "none")
  p10f <- p10f + guides(fill = "none", color = "none")

  (p10a | p10b) / (p10c | p10d) / (p10e | p10f) +
    plot_layout(guides = "collect") &
    theme_ee() &
    theme(legend.position = "bottom",
          legend.box = "vertical",
          legend.box.just = "center",
          legend.margin = margin(t = 6, b = 6, l = 0, r = 0),
          plot.margin = margin(4, 8, 6, 4))
}

# =============================================================================
# Fig 11: Painel RDG e Cambio (4 graficos) — MC fan charts
# (a) RDG: deterministico + MC fan chart
# (b) Taxa de crescimento do RDG: MC fan chart (quantis diferenciados)
# (c) Cambio real (Er): deterministico + MC fan chart
# (d) Taxa de variacao cambial nominal (et): MC fan chart
# =============================================================================
make_fig_rdg_cambio <- function(res_all, mc_stats_list) {
  ALL3 <- c("Baseline", "High climate damage", "Low climate damage")

  # (a) RDG — MC fan chart (mediana + bandas q05-q95, q25-q75)
  p11a <- fan_chart_compare(mc_stats_list, "rdg", "Growth rate",
                            "(a) Green R&D growth: MC fan chart")

  # (b) Taxa de crescimento do RDG (Delta rdg / rdg)
  # Computar a partir dos quantis MC: diferenciar cada quantil anualmente
  p11b <- .fan_chart_growth(mc_stats_list, "rdg", "Rate of change",
                            "(b) RDG growth rate: MC fan chart")

  # (c) Cambio real (Er) — MC fan chart
  p11c <- fan_chart_compare(mc_stats_list, "Er", "Real exchange rate",
                            "(c) Real exchange rate: MC fan chart")

  # (d) Variacao cambial nominal (et) — MC fan chart
  # et eh a taxa de variacao do cambio nominal (Eq.28), ja em forma de taxa
  p11d <- fan_chart_compare(mc_stats_list, "et", "Nominal rate change",
                            "(d) Exchange rate change: MC fan chart")

  # Remover legendas duplicadas dos paineis MC (mesmo padrao fig9/fig10)
  p11b <- p11b + guides(fill = "none", color = "none")
  p11c <- p11c + guides(fill = "none", color = "none")
  p11d <- p11d + guides(fill = "none", color = "none")

  (p11a | p11b) / (p11c | p11d) +
    plot_layout(guides = "collect") &
    theme_ee() &
    theme(legend.position = "bottom",
          legend.box = "vertical",
          legend.box.just = "center",
          legend.margin = margin(t = 4, b = 6, l = 0, r = 0),
          plot.margin = margin(4, 8, 6, 4))
}

#' Fan chart de taxa de crescimento derivada dos quantis MC
#' Computa Delta q / q para cada quantil (q05, q25, q50, q75, q95)
#' e plota como fan chart comparativo entre cenarios.
.fan_chart_growth <- function(mc_stats_list, varname, ylab, title) {
  scn_names <- names(mc_stats_list)
  qcols <- c("q05", "q25", "q50", "q75", "q95")

  df_list <- lapply(scn_names, function(nm) {
    st <- mc_stats_list[[nm]][[varname]]
    st$scenario <- nm
    st
  })
  df <- do.call(rbind, df_list)

  # Agregar a medias anuais
  df <- df |>
    mutate(.yr = floor(year)) |>
    group_by(scenario, .yr) |>
    summarise(across(all_of(qcols), mean), .groups = "drop") |>
    rename(year = .yr) |>
    arrange(scenario, year)

  # Computar taxa de crescimento: (q_t - q_{t-1}) / |q_{t-1}|
  df <- df |>
    group_by(scenario) |>
    mutate(across(all_of(qcols),
                  ~ (.x - lag(.x)) / pmax(abs(lag(.x)), 1e-8),
                  .names = "{.col}")) |>
    ungroup() |>
    filter(!is.na(q50))

  ggplot(df, aes(x = year, fill = scenario, color = scenario)) +
    geom_ribbon(aes(ymin = q05, ymax = q95), alpha = 0.08, color = NA) +
    geom_ribbon(aes(ymin = q25, ymax = q75), alpha = 0.18, color = NA) +
    geom_line(aes(y = q50), linewidth = 0.45) +
    scale_fill_manual(values = CLR[scn_names], labels = SCN_LABELS[scn_names]) +
    scale_color_manual(values = CLR[scn_names], labels = SCN_LABELS[scn_names]) +
    scale_x_continuous(breaks = pretty_breaks(6),
                       expand = expansion(mult = c(0.01, 0.02))) +
    scale_y_continuous(labels = label_number()) +
    labs(title = title, y = ylab, x = NULL) +
    theme_ee() +
    guides(fill  = legend_one_row(1),
           color = legend_one_row(1))
}

# =============================================================================
# Fig 1 MC: Macroeconomic dynamics — MC fan charts (6 paineis)
# Versao Monte Carlo da Fig 1 (deterministico)
# (a) BOP-constrained growth, (b) Effective growth, (c) Domestic demand,
# (d) Sovereign risk (EMBI), (e) Export elasticity, (f) Import elasticity
# =============================================================================
make_fig1_mc <- function(mc_stats_list) {
  vars   <- c("ybp",         "ye",          "yd",
              "embi",        "eps",         "pi")
  ylabs  <- c("Growth rate", "Growth rate", "Growth rate",
              "Index",       "Elasticity",  "Elasticity")
  titles <- c("(a) BOP-constrained growth", "(b) Effective growth",
              "(c) Domestic demand growth",  "(d) Sovereign risk (EMBI)",
              "(e) Export income elasticity","(f) Import income elasticity")

  plots <- lapply(seq_along(vars), function(j) {
    p <- fan_chart_compare(mc_stats_list, vars[j], ylabs[j], titles[j])
    # Remover legendas individuais exceto do primeiro painel
    if (j > 1) p <- p + guides(fill = "none", color = "none")
    p
  })

  (plots[[1]] | plots[[2]]) / (plots[[3]] | plots[[4]]) / (plots[[5]] | plots[[6]]) +
    plot_layout(guides = "collect") &
    theme_ee() &
    theme(legend.position = "bottom",
          legend.box = "vertical",
          legend.box.just = "center",
          legend.margin = margin(t = 4, b = 6, l = 0, r = 0),
          plot.margin = margin(4, 8, 6, 4))
}

# =============================================================================
# Fig MC7: Macro dynamics EXTENDED — MC fan charts (4x2 = 8 paineis)
# Acopla os 6 paineis do mc6 + Green R&D growth (rdg) + Real exchange rate (Er)
# Layout (4 linhas x 2 colunas):
#   Row 1: (a) BOP growth       | (b) Effective growth
#   Row 2: (c) Domestic demand  | (d) Sovereign risk (EMBI)
#   Row 3: (e) Export elast     | (f) Import elast
#   Row 4: (g) Green R&D        | (h) Real exchange rate
# =============================================================================
make_fig_mc7_extended <- function(mc_stats_list) {
  vars   <- c("ybp",         "ye",
              "yd",          "embi",
              "eps",         "pi",
              "rdg",         "Er")
  ylabs  <- c("Growth rate", "Growth rate",
              "Growth rate", "Index",
              "Elasticity",  "Elasticity",
              "Growth rate", "Real exchange rate")
  titles <- c("(a) BOP-constrained growth",  "(b) Effective growth",
              "(c) Domestic demand growth",   "(d) Sovereign risk (EMBI)",
              "(e) Export income elasticity", "(f) Import income elasticity",
              "(g) Green R&D growth",         "(h) Real exchange rate")

  plots <- lapply(seq_along(vars), function(j) {
    p <- fan_chart_compare(mc_stats_list, vars[j], ylabs[j], titles[j])
    # Remover legendas individuais exceto do primeiro painel
    if (j > 1) p <- p + guides(fill = "none", color = "none")
    # Ajustar margens internas para evitar sobreposicao
    p <- p + theme(plot.margin = margin(6, 10, 6, 6),
                   plot.title  = element_text(size = 8, margin = margin(b = 4)),
                   axis.title.y = element_text(size = 7))
    p
  })

  # Layout 4x2 (4 linhas, 2 colunas)
  (plots[[1]] | plots[[2]]) /
  (plots[[3]] | plots[[4]]) /
  (plots[[5]] | plots[[6]]) /
  (plots[[7]] | plots[[8]]) +
    plot_layout(guides = "collect") &
    theme_ee() &
    theme(legend.position = "bottom",
          legend.box = "vertical",
          legend.box.just = "center",
          legend.margin = margin(t = 4, b = 6, l = 0, r = 0),
          plot.margin = margin(6, 10, 6, 6))
}

# =============================================================================
# Fig MC8: OSIN / Elasticity panel — MC fan charts (3x2 = 6 paineis)
# Combina paineis MC da fig9 (OSIN + domestic debt) com fan charts da fig10
# Todos os titulos sem "MC fan chart"
# Layout (3 linhas x 2 colunas):
#   Row 1: (a) Original sin              | (b) Domestic debt / GDP
#   Row 2: (c) Export income elasticity   | (d) Import income elasticity
#   Row 3: (e) Elasticity gap             | (f) OSIN growth
# =============================================================================
make_fig_osin_elasticity <- function(mc_stats_list) {
  scn_names <- names(mc_stats_list)

  # --- (a) OSIN MC fan chart ---
  pa <- fan_chart_compare(mc_stats_list, "OSIN", "OSIN (ratio)",
                          "(a) Original sin")

  # --- (b) Domestic debt / GDP MC fan chart ---
  pb <- fan_chart_compare(mc_stats_list, "indebty_ratio", "Ratio",
                          "(b) Domestic debt / GDP")

  # --- (c) Export income elasticity MC fan chart ---
  pc <- fan_chart_compare(mc_stats_list, "eps", "Elasticity",
                          "(c) Export income elasticity")

  # --- (d) Import income elasticity MC fan chart ---
  pd <- fan_chart_compare(mc_stats_list, "pi", "Elasticity",
                          "(d) Import income elasticity")

  # --- (e) Elasticity gap MC fan chart (eps - pi, construido dos quantis) ---
  df_gap_mc_list <- lapply(scn_names, function(nm) {
    eps_s <- mc_stats_list[[nm]][["eps"]]
    pi_s  <- mc_stats_list[[nm]][["pi"]]
    data.frame(
      year     = eps_s$year,
      scenario = nm,
      q05  = eps_s$q05  - pi_s$q95,
      q25  = eps_s$q25  - pi_s$q75,
      q50  = eps_s$q50  - pi_s$q50,
      q75  = eps_s$q75  - pi_s$q25,
      q95  = eps_s$q95  - pi_s$q05
    )
  })
  df_gap_mc <- do.call(rbind, df_gap_mc_list)

  qcols <- c("q05", "q25", "q50", "q75", "q95")
  df_gap_mc <- df_gap_mc |>
    mutate(.yr = floor(year)) |>
    group_by(scenario, .yr) |>
    summarise(across(all_of(qcols), mean), .groups = "drop") |>
    rename(year = .yr)

  pe <- ggplot(df_gap_mc, aes(x = year, fill = scenario, color = scenario)) +
    geom_hline(yintercept = 0, color = "#bbbbbb", linewidth = 0.25) +
    geom_ribbon(aes(ymin = q05, ymax = q95), alpha = 0.08, color = NA) +
    geom_ribbon(aes(ymin = q25, ymax = q75), alpha = 0.18, color = NA) +
    geom_line(aes(y = q50), linewidth = 0.45) +
    scale_fill_manual(values = CLR[scn_names], labels = SCN_LABELS[scn_names]) +
    scale_color_manual(values = CLR[scn_names], labels = SCN_LABELS[scn_names]) +
    scale_x_continuous(breaks = pretty_breaks(6),
                       expand = expansion(mult = c(0.01, 0.02))) +
    scale_y_continuous(labels = label_number()) +
    labs(title = "(e) Elasticity gap (epsilon - pi)",
         y = "epsilon - pi", x = NULL) +
    theme_ee() +
    guides(fill  = legend_one_row(1),
           color = legend_one_row(1))

  # --- (f) OSIN growth MC fan chart ---
  pf <- fan_chart_compare(mc_stats_list, "osin", "Growth rate",
                          "(f) Original sin growth")

  # Remover legendas duplicadas de todos exceto o primeiro
  pb <- pb + guides(fill = "none", color = "none")
  pc <- pc + guides(fill = "none", color = "none")
  pd <- pd + guides(fill = "none", color = "none")
  pe <- pe + guides(fill = "none", color = "none")
  pf <- pf + guides(fill = "none", color = "none")

  # Layout 3x2
  (pa | pb) / (pc | pd) / (pe | pf) +
    plot_layout(guides = "collect") &
    theme_ee() &
    theme(legend.position = "bottom",
          legend.box = "vertical",
          legend.box.just = "center",
          legend.margin = margin(t = 4, b = 6, l = 0, r = 0),
          plot.margin = margin(6, 10, 6, 6))
}
