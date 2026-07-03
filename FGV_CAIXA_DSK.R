# =============================================================================
# MODELO BOP-CONSTRAINED + CLIMA K+S/LSD
# Arquivo principal: FGV_CAIXA_DSK.R
# ---------
# Referencia: Ecol_Eco_formatted_EcolEcon.docx
# Estrutura:
#   src/simulacao_revised.R — parametros, caixa climatica, simulador
#   src/analises.R   — motor Monte Carlo, estatisticas, diagnosticos
#   src/plots.R      — tema, funcoes de grafico, geradores de figuras
# =============================================================================
# Run from the repository root (all paths below are relative to it).
# In RStudio: Session > Set Working Directory > To Project Directory,
# or from the command line: Rscript FGV_CAIXA_DSK.R
stopifnot(file.exists("src/simulacao_revised.R"))
rm(list = ls())

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(tidyr)
  library(scales)
  library(patchwork)
})

# =============================================================================
# SOURCE: carregar modulos
# =============================================================================
source("src/simulacao_revised.R")
source("src/analises.R")
source("src/plots.R")

# =============================================================================
# CONFIGURACAO GLOBAL
# =============================================================================
Tsim       <- 900       # periodos (900 meses = 75 anos: 2025-2100)
start_year <- 2025
N_mc       <- 500       # rodadas Monte Carlo (500 runs por cenario)

# =============================================================================
# CENARIOS (Secao 8 do paper)
# Pergunta de pesquisa: como danos climaticos amplificam o original sin
# em economias em desenvolvimento via canais economico-climaticos?
#
# Estrategia: Baseline (calibracao padrao) vs High Climate Damage
# (frequencia e intensidade amplificadas de choques climaticos)
#
# Parametros de dano por cenario:
#   d0       — dano-base (quando temperatura estavel)
#   d1_dam   — sensibilidade ao aquecimento (Delta Tm)
#   sigma_d  — desvio-padrao do choque de dano (frequencia)
#   phi4     — peso do canal climatico no EMBI (transmissao)
# =============================================================================

scn_baseline <- list(
  name           = "Baseline",
  t_policy       = Inf,        # sem politica ativa
  ramp           = 1,
  g_world_base   = 0.0012,
  g_world_target = 0.0012,     # sem transicao global
  tau_m_pol      = 0.0,
  tau_var_pol    = 0.0,
  tau2_factor    = 1.0,        # mudanca estrutural padrao
  sigma_z        = 0.10,
  # Parametros de dano climatico: calibracao padrao
  d0             = 0.0,        # sem dano-base
  d1_dam         = 0.5,        # sensibilidade padrao
  sigma_d        = 0.002,      # volatilidade padrao
  phi4           = 0.50        # transmissao clima->EMBI padrao
)

# Simetria multiplicativa: High = BL * 2.0, Low = BL * 0.5
# Ratio High/Low = 4x, simetrico em log em torno do Baseline
# d0 eh excepcao: BL=0, High=+d, Low=0 (dano-base nao pode ser negativo)
scn_high_damage <- list(
  name           = "High climate damage",
  t_policy       = Inf,        # sem politica ativa (isolando efeito do dano)
  ramp           = 1,
  g_world_base   = 0.0012,
  g_world_target = 0.0012,     # mesmo cenario global de emissoes
  tau_m_pol      = 0.0,
  tau_var_pol    = 0.0,
  tau2_factor    = 1.0,        # mesma mudanca estrutural
  sigma_z        = 0.10,
  # Parametros de dano climatico: AMPLIFICADOS (BL * 2.0)
  d0             = 0.003,      # dano-base positivo (estresse cronico)
  d1_dam         = 1.0,        # sensibilidade 2x Baseline (0.5 * 2.0)
  sigma_d        = 0.004,      # volatilidade 2x Baseline (0.002 * 2.0)
  phi4           = 1.00        # transmissao clima->EMBI 2x Baseline (0.50 * 2.0)
)

scn_low_damage <- list(
  name           = "Low climate damage",
  t_policy       = Inf,
  ramp           = 1,
  g_world_base   = 0.0012,
  g_world_target = 0.0012,
  tau_m_pol      = 0.0,
  tau_var_pol    = 0.0,
  tau2_factor    = 1.0,
  sigma_z        = 0.10,
  # Parametros de dano climatico: ATENUADOS (BL * 0.5)
  d0             = 0.0,        # sem dano-base (nao pode ser negativo)
  d1_dam         = 0.25,       # sensibilidade 0.5x Baseline (0.5 * 0.5)
  sigma_d        = 0.001,      # volatilidade 0.5x Baseline (0.002 * 0.5)
  phi4           = 0.25        # transmissao clima->EMBI 0.5x Baseline (0.50 * 0.5)
)

# =============================================================================
# PARTE 1: SIMULACAO DETERMINISTICA (seed fixa para referencia)
# =============================================================================
message("=== Simulacao deterministica (seed=42) ===")
res_baseline   <- simulate_model(scn_baseline,    Tsim = Tsim, start_year = start_year, seed = 42)
res_high_dam   <- simulate_model(scn_high_damage, Tsim = Tsim, start_year = start_year, seed = 42)
res_low_dam    <- simulate_model(scn_low_damage,  Tsim = Tsim, start_year = start_year, seed = 42)
res_all        <- bind_rows(res_baseline, res_high_dam, res_low_dam)
message("Simulacao deterministica concluida.\n")

# =============================================================================
# PARTE 2: SIMULACAO MONTE CARLO (componentes estocasticos)
# =============================================================================
message(sprintf("=== Simulacao Monte Carlo (N_mc=%d, 3 cenarios) ===", N_mc))
mc_baseline <- run_monte_carlo(scn_baseline,    N_mc = N_mc, Tsim = Tsim, start_year = start_year)
mc_high_dam <- run_monte_carlo(scn_high_damage, N_mc = N_mc, Tsim = Tsim, start_year = start_year)
mc_low_dam  <- run_monte_carlo(scn_low_damage,  N_mc = N_mc, Tsim = Tsim, start_year = start_year)
message("Monte Carlo concluido (3 cenarios).\n")

# Estatisticas MC para variaveis-chave
key_vars <- c("ye", "ybp", "yd", "embi", "eps", "pi",
              "T_atm", "M_co2", "D_phys", "Omega_clim",
              "N_world", "N_dev", "gn", "rdg", "theta",
              "OSIN", "osin", "ExDebtRes", "InDebt", "indebty_ratio",
              "Er", "et")

mc_stats_bl  <- mc_summary_all(mc_baseline, key_vars)
mc_stats_hd  <- mc_summary_all(mc_high_dam, key_vars)
mc_stats_ld  <- mc_summary_all(mc_low_dam,  key_vars)
mc_stats_list <- list("Baseline"            = mc_stats_bl,
                      "High climate damage" = mc_stats_hd,
                      "Low climate damage"  = mc_stats_ld)

# Tabela terminal (3 cenarios)
terminal_tbl <- mc_terminal_table(
  list(mc_baseline, mc_high_dam, mc_low_dam),
  c("ye", "T_atm", "M_co2", "D_phys", "eps", "embi", "OSIN", "Omega_clim")
)
message("Tabela de estatisticas terminais:")
print(terminal_tbl)

# Correlacoes estocasticas (3 cenarios)
corr_vars <- c("ye", "T_atm", "embi", "eps", "OSIN", "D_phys")
corr_bl <- mc_stochastic_corr(mc_baseline, corr_vars)
corr_hd <- mc_stochastic_corr(mc_high_dam, corr_vars)
corr_ld <- mc_stochastic_corr(mc_low_dam,  corr_vars)
message("\nCorrelacao chi_z vs resultados (Baseline):")
print(corr_bl)
message("\nCorrelacao chi_z vs resultados (High climate damage):")
print(corr_hd)
message("\nCorrelacao chi_z vs resultados (Low climate damage):")
print(corr_ld)

# =============================================================================
# PARTE 2b: ESTATISTICAS COMPARATIVAS ENTRE CENARIOS
# =============================================================================
message("\n=== Estatisticas comparativas entre cenarios ===")

# Variaveis e labels para comparacao — incluindo OSIN (original sin)
comp_vars   <- c("ye", "ybp", "yd", "embi", "eps", "pi",
                  "T_atm", "M_co2", "D_phys", "Omega_clim",
                  "OSIN", "osin", "gn")
comp_labels <- c("Effective growth", "BOP growth", "Domestic demand",
                 "EMBI", "Export elast.", "Import elast.",
                 "Temperature", "CO2 (ppm)", "Phys. damage", "Omega",
                 "Original sin", "OSIN growth", "Emission growth")

mc_comp_list <- list("Baseline"            = mc_baseline,
                     "High climate damage" = mc_high_dam,
                     "Low climate damage"  = mc_low_dam)
stat_results <- mc_print_comparison(mc_comp_list, comp_vars, comp_labels,
                                    warmup = 12, digits = 4,
                                    save_dir = "output_tables")

# =============================================================================
# PARTE 2c: ESTATISTICAS PARA O PAPER (formato IAM padrao)
# Tabela terminal, effect sizes, climate trap test
# =============================================================================
message("\n=== Estatisticas formatadas para o paper ===")
paper_results <- mc_print_paper_results(mc_comp_list, save_dir = "output_tables")

# =============================================================================
# PARTE 3: GRAFICOS — Deterministicos (Figs 1-4)
# =============================================================================
message("\n=== Gerando graficos ===")

fig1 <- make_fig1(res_all)
fig2 <- make_fig2(res_all)
fig3 <- make_fig3(res_all)
fig4 <- make_fig4(res_all, res_baseline)

# Salvar deterministicos
# --- Dimensoes Word A4: W2COL = 16cm (~6.3in) ---
# 2x3 paineis: height ~ 1.05*W  => ~16.8 cm (cabe em 1 pagina com legenda)
# 2x2 paineis: height ~ 0.80*W  => ~12.8 cm
# 2x1 paineis: height ~ 0.45*W  => ~7.2 cm
# tornado:     height ~ 0.55*W  => ~8.8 cm
ggsave("fig1_macro_dynamics.tiff", fig1,
       width = W2COL, height = W2COL * 1.05,
       units = "in", dpi = 300, compression = "lzw")
ggsave("fig2_structural_change.tiff", fig2,
       width = W2COL, height = W2COL * 0.80,
       units = "in", dpi = 300, compression = "lzw")
ggsave("fig3_climate_feedback.tiff", fig3,
       width = W2COL, height = W2COL * 0.80,
       units = "in", dpi = 300, compression = "lzw")
ggsave("fig4_emissions_carbon.tiff", fig4,
       width = W2COL, height = W2COL * 0.80,
       units = "in", dpi = 300, compression = "lzw")

# =============================================================================
# PARTE 3b: GRAFICOS — Monte Carlo (Figs MC1-MC5 + diagnosticos)
# Padrao IAM: violin plots, overlay densities, threshold comparison
# =============================================================================
fig_mc1 <- make_fig_mc_macro(mc_stats_list, N_mc = N_mc)
fig_mc2 <- make_fig_mc_climate(mc_stats_list, N_mc = N_mc)
fig_mc3 <- make_fig_mc_violin(mc_comp_list)                      # violin + box (3 cenarios)
fig_mc4 <- make_fig_threshold_compare(mc_comp_list)              # threshold (3 cenarios)
fig_mc5 <- make_fig_mc_density_overlay(mc_comp_list)             # overlay density (3 cenarios)

ggsave("fig_mc1_fan_macro.tiff", fig_mc1,
       width = W2COL, height = W2COL * 0.80,
       units = "in", dpi = 300, compression = "lzw")
ggsave("fig_mc2_fan_climate.tiff", fig_mc2,
       width = W2COL, height = W2COL * 0.80,
       units = "in", dpi = 300, compression = "lzw")
ggsave("fig_mc3_violin.tiff", fig_mc3,
       width = W2COL, height = W2COL * 0.80,
       units = "in", dpi = 300, compression = "lzw")
ggsave("fig_mc4_threshold.tiff", fig_mc4,
       width = W2COL, height = W2COL * 0.80,
       units = "in", dpi = 300, compression = "lzw")
ggsave("fig_mc5_density_overlay.tiff", fig_mc5,
       width = W2COL, height = W2COL * 0.80,
       units = "in", dpi = 300, compression = "lzw")

# --- Fig MC6 NEW: Macro dynamics MC fan chart (6 paineis, espelho da Fig 1) ---
message("  Gerando Fig.MC6: Macro dynamics MC (6 panels)...")
fig_mc6 <- make_fig1_mc(mc_stats_list)

ggsave("fig_mc6_macro_dynamics.tiff", fig_mc6,
       width = W2COL, height = W2COL * 1.05,
       units = "in", dpi = 300, compression = "lzw")

# --- Fig MC7 NEW: Macro dynamics EXTENDED (2x4: mc6 + rdg + Er) ---
message("  Gerando Fig.MC7: Macro dynamics extended (8 panels = mc6 + rdg + Er)...")
fig_mc7 <- make_fig_mc7_extended(mc_stats_list)

ggsave("fig_mc7_macro_extended.tiff", fig_mc7,
       width = W2COL, height = W2COL * 1.60,
       units = "in", dpi = 300, compression = "lzw")

# --- Fig A1: Consistencia ye = min(ybp, yd) e artefato de Jensen ---
fig_a1 <- make_fig_jensen(res_baseline)
ggsave("fig_a1_jensen_consistency.tiff", fig_a1,
       width = W2COL, height = W2COL * 0.88,
       units = "in", dpi = 300, compression = "lzw")

# =============================================================================
# PARTE 3c: GRAFICOS ADICIONAIS — Padrao IAM papers
# Referencia: Lamperti et al. (2018, Ecol.Econ.), DSK conventions
# =============================================================================

# --- Fig 5 NEW: Climate trap mechanism (scatter phase diagrams) ---
# Responde diretamente a pergunta de pesquisa:
# "How climate damages amplify original sin through economic-climate channels?"
message("  Gerando Fig.5: Climate trap mechanism...")
fig5 <- make_fig_climate_trap(mc_comp_list)

ggsave("fig5_climate_trap.tiff", fig5,
       width = W2COL, height = W2COL * 0.80,
       units = "in", dpi = 300, compression = "lzw")

# --- Fig 6 NEW: Climate damage differential (High damage - Baseline) ---
# Fan chart das diferencas mediana + IQR + CI90
message("  Gerando Fig.6: Climate damage differential...")
fig6 <- make_fig_policy_diff(mc_stats_list)

ggsave("fig6_policy_diff.tiff", fig6,
       width = W2COL, height = W2COL * 0.80,
       units = "in", dpi = 300, compression = "lzw")

# --- Fig 7 NEW: Sensitivity tornado plot ---
message("  Gerando Fig.7: Sensitivity tornado...")
fig7 <- make_fig_tornado(mc_baseline, scn_high_damage, Tsim, start_year)

ggsave("fig7_tornado.tiff", fig7,
       width = W2COL, height = W2COL * 0.55,
       units = "in", dpi = 300, compression = "lzw")

# --- Fig 8: Dinamica termica e perfil oceanico (antigo Fig 7) ---
df_therm <- res_baseline |>
  select(year, Tm_layer, Td1, Td2, Td3, Td4) |>
  pivot_longer(-year, names_to = "Layer", values_to = "degC") |>
  mutate(Layer = factor(Layer,
    levels = c("Tm_layer", "Td1", "Td2", "Td3", "Td4"),
    labels = c("Surface", "300 m", "600 m", "1900 m", "3700 m")))

therm_pal <- c("Surface" = "#b5172a", "300 m" = "#d4683c",
               "600 m" = "#e09f3e", "1900 m" = "#457b9d",
               "3700 m" = "#1d3557")

p8a <- ggplot(df_therm, aes(year, degC, color = Layer)) +
  geom_line(linewidth = LWD) +
  scale_color_manual(values = therm_pal) +
  scale_x_continuous(breaks = pretty_breaks(6)) +
  labs(title = "(a) Ocean-layer temperature anomalies\n(baseline)",
       y = expression(Delta*"T ("*degree*"C)"), x = "Year") +
  theme_ee() +
  guides(color = legend_two_rows(1)) +
  theme(legend.margin = margin(t = 2, b = 2))

ALL3 <- c("Baseline", "High climate damage", "Low climate damage")
p8b <- lp(res_all, "T_atm", expression(Delta*"T ("*degree*"C)"),
          "(b) Surface temperature\nacross scenarios", scns = ALL3)

p8d <- lp(res_all, "F_co2", expression("W/m"^2),
          "(c) Radiative forcing", scns = ALL3) +
  labs(x = "Year")

fig8 <- (p8a | p8b) / (p8d | plot_spacer()) +
  plot_layout(guides = "collect") &
  theme_ee() &
  theme(legend.position = "bottom",
        legend.box = "vertical",
        legend.box.just = "center",
        legend.margin = margin(t = 4, b = 6, l = 0, r = 0),
        plot.margin = margin(4, 8, 6, 4))

ggsave("fig8_thermal_ocean.tiff", fig8,
       width = W2COL, height = W2COL * 0.92,
       units = "in", dpi = 300, compression = "lzw")

# --- Fig 9 NEW: OSIN analysis panel ---
message("  Gerando Fig.9: OSIN analysis panel...")
fig9 <- make_fig_osin(res_all, mc_stats_list)

ggsave("fig9_osin_analysis.tiff", fig9,
       width = W2COL, height = W2COL * 1.10,
       units = "in", dpi = 300, compression = "lzw")

# --- Fig 10 NEW: Elasticity differential panel ---
message("  Gerando Fig.10: Elasticity differential panel...")
fig10 <- make_fig_elasticities(res_all, mc_stats_list)

ggsave("fig10_elasticities.tiff", fig10,
       width = W2COL, height = W2COL * 1.10,
       units = "in", dpi = 300, compression = "lzw")

# --- Fig MC8 NEW: OSIN / Elasticity panel (3x2: OSIN + debt + elasticities MC) ---
message("  Gerando Fig.MC8: OSIN / Elasticity panel (6 panels)...")
fig_mc8 <- make_fig_osin_elasticity(mc_stats_list)

ggsave("fig_mc8_osin_elasticity.tiff", fig_mc8,
       width = W2COL, height = W2COL * 1.10,
       units = "in", dpi = 300, compression = "lzw")

# --- Fig 11 NEW: Painel RDG e Cambio (4 graficos) ---
message("  Gerando Fig.11: RDG e Cambio panel...")
fig11 <- make_fig_rdg_cambio(res_all, mc_stats_list)

ggsave("fig11_rdg_cambio.tiff", fig11,
       width = W2COL, height = W2COL * 0.80,
       units = "in", dpi = 300, compression = "lzw")

# --- Fig A2: MC convergence comparison (3 cenarios) ---
fig_a2 <- make_fig_mc_convergence_compare(mc_comp_list)
ggsave("fig_a2_convergence.tiff", fig_a2,
       width = W2COL, height = W2COL * 0.45,
       units = "in", dpi = 300, compression = "lzw")

# =============================================================================
# SALVAR TAMBEM EM PNG (melhor compatibilidade Word)
# =============================================================================
message("\n=== Salvando copias PNG para Word ===")
fig_list <- list(
  fig1 = list(obj = fig1, file = "fig1_macro_dynamics.png",    h = 1.05),
  fig2 = list(obj = fig2, file = "fig2_structural_change.png", h = 0.80),
  fig3 = list(obj = fig3, file = "fig3_climate_feedback.png",  h = 0.80),
  fig4 = list(obj = fig4, file = "fig4_emissions_carbon.png",  h = 0.80),
  mc1  = list(obj = fig_mc1, file = "fig_mc1_fan_macro.png",   h = 0.80),
  mc2  = list(obj = fig_mc2, file = "fig_mc2_fan_climate.png", h = 0.80),
  mc3  = list(obj = fig_mc3, file = "fig_mc3_violin.png",      h = 0.80),
  mc4  = list(obj = fig_mc4, file = "fig_mc4_threshold.png",   h = 0.80),
  mc5  = list(obj = fig_mc5, file = "fig_mc5_density_overlay.png", h = 0.80),
  mc6  = list(obj = fig_mc6, file = "fig_mc6_macro_dynamics.png",  h = 1.05),
  mc7  = list(obj = fig_mc7, file = "fig_mc7_macro_extended.png", h = 1.60),
  mc8  = list(obj = fig_mc8, file = "fig_mc8_osin_elasticity.png", h = 1.10),
  a1   = list(obj = fig_a1,  file = "fig_a1_jensen_consistency.png", h = 0.88),
  f5   = list(obj = fig5,    file = "fig5_climate_trap.png",   h = 0.80),
  f6   = list(obj = fig6,    file = "fig6_policy_diff.png",    h = 0.80),
  f7   = list(obj = fig7,    file = "fig7_tornado.png",        h = 0.55),
  f8   = list(obj = fig8,    file = "fig8_thermal_ocean.png",  h = 0.92),
  f9   = list(obj = fig9,    file = "fig9_osin_analysis.png",  h = 1.10),
  f10  = list(obj = fig10,   file = "fig10_elasticities.png",  h = 1.10),
  f11  = list(obj = fig11,   file = "fig11_rdg_cambio.png",    h = 0.80),
  a2   = list(obj = fig_a2,  file = "fig_a2_convergence.png",  h = 0.45)
)
for (fg in fig_list) {
  ggsave(fg$file, fg$obj,
         width = W2COL, height = W2COL * fg$h,
         units = "in", dpi = 300, bg = "white")
}
message("  PNGs salvos com sucesso.")

# =============================================================================
# FIM
# =============================================================================
message("\n=== Todas as figuras salvas (TIFF 300 DPI) ===")
message("  Deterministicas: fig1-fig4 (macro, structural, climate, emissions)")
message("  Climate trap:    fig5 (scatter D vs EMBI vs ye)")
message("  Damage diff:     fig6 (High damage - Baseline fan charts)")
message("  Sensitivity:     fig7 (tornado plot)")
message("  Thermal/ocean:   fig8 (stratification)")
message("  OSIN analysis:   fig9 (level, growth, debt composition)")
message("  Elasticities:    fig10 (epsilon vs pi, gap, MC)")
message("  RDG & Cambio:    fig11 (rdg, rdg growth, Er, Er growth)")
message("  Monte Carlo:     fig_mc1 (fan macro), fig_mc2 (fan climate)")
message("                   fig_mc3 (violin), fig_mc4 (threshold compare)")
message("                   fig_mc6 (macro dynamics 6-panel fan chart)")
message("                   fig_mc7 (macro dynamics extended 4x2: mc6 + rdg + Er)")
message("                   fig_mc8 (OSIN / elasticity 3x2 panel)")
message("                   fig_mc5 (overlay density)")
message("  Appendix:        fig_a1 (Jensen), fig_a2 (convergence)")
message("  Paper tables:    output_tables/paper_*.csv")
message(sprintf("  N_mc = %d rodadas x 3 cenarios = %d rodadas totais", N_mc, N_mc * 3))
