# =============================================================================
# roda_comparacao_GE1.R  —  Modelo GE1 (1a revisao) x REVISED (submetido/GE5)
# -----------------------------------------------------------------------------
# GE1  = src/simulacao_GE1.R      (fiel ao N-LAS-IAM_vf_submission_GE1.docx)
# REV  = src/simulacao_revised.R  (versao submetida atual, com ancoras)
# Ambos deterministicos (seed=42), mesmos 3 cenarios de FGV_CAIXA_DSK.R.
# Saidas em comparacao_GE1/: tabela_terminal.csv, diferencas.csv, cmp_*.png
# =============================================================================
suppressPackageStartupMessages({ library(ggplot2); library(dplyr); library(tidyr) })
# Run from the repository root (all paths below are relative to it).
stopifnot(file.exists("src/simulacao_GE1.R"), file.exists("src/simulacao_revised.R"))

Tsim <- 900; start_year <- 2025
outdir <- "comparacao_GE1"; dir.create(outdir, showWarnings = FALSE)

# --- Carrega cada modelo em seu proprio environment (evita colisao de nomes) ---
env_ge1 <- new.env(); sys.source("src/simulacao_GE1.R",     envir = env_ge1)
env_rev <- new.env(); assign("NEW_MODEL", TRUE, env_rev)
sys.source("src/simulacao_revised.R", envir = env_rev)
sim_ge1 <- get("simulate_model", env_ge1)
sim_rev <- get("simulate_model", env_rev)

# --- Cenarios (identicos aos de FGV_CAIXA_DSK.R) ---
scn_b <- list(name="Baseline", t_policy=Inf, ramp=1, g_world_base=0.0012, g_world_target=0.0012,
  tau_m_pol=0, tau_var_pol=0, tau2_factor=1.0, sigma_z=0.10, d0=0.0,   d1_dam=0.50, sigma_d=0.002, phi4=0.50)
scn_h <- modifyList(scn_b, list(name="High climate damage", d0=0.003, d1_dam=1.00, sigma_d=0.004, phi4=1.00))
scn_l <- modifyList(scn_b, list(name="Low climate damage",  d0=0.0,   d1_dam=0.25, sigma_d=0.001, phi4=0.25))
scns <- list(scn_b, scn_h, scn_l)

run_all <- function(simfun, tag) {
  out <- bind_rows(lapply(scns, function(s) simfun(s, Tsim=Tsim, start_year=start_year, seed=42)))
  out$model <- tag; out
}
message("== GE1 =="); res_ge1 <- run_all(sim_ge1, "GE1")
message("== REVISED =="); res_rev <- run_all(sim_rev, "revised")
res <- bind_rows(res_ge1, res_rev)
res$model <- factor(res$model, levels = c("GE1", "revised"))

# R&D/PIB intensity (RD_lvl nao retornado; reconstruir de rdg vs Y)
res <- res %>% group_by(model, scenario) %>%
  mutate(rd_gdp = cumprod(1 + rdg) / (Y / first(Y))) %>% ungroup()

# --- Tabela terminal ---
key <- c("ye","embi","OSIN","theta","indebty_ratio","gn","rd_gdp")
tab <- res %>% group_by(scenario, model) %>%
  summarise(across(all_of(key), ~ tail(.x, 1)), .groups="drop") %>% arrange(scenario, model)
write.csv(tab, file.path(outdir, "tabela_terminal.csv"), row.names = FALSE)
cat("\n===== Valores terminais (GE1 x revised) =====\n"); print(as.data.frame(tab), digits=4)

# NA/explosao check
chk <- res %>% group_by(model) %>%
  summarise(any_na = any(is.na(ye)), max_rdgdp = max(rd_gdp, na.rm=TRUE),
            max_debtY = max(indebty_ratio, na.rm=TRUE), .groups="drop")
cat("\n===== Sanidade =====\n"); print(as.data.frame(chk), digits=4)

# --- Overlay plots ---
vars <- c(ye="Crescimento efetivo (ye)", embi="EMBI (risco soberano)", OSIN="Original sin (OSIN)",
          theta="Green share (theta)", indebty_ratio="Divida interna / PIB", gn="Cresc. emissoes (gn)",
          rd_gdp="Intensidade R&D/PIB", Ex="Cambio nominal (nivel EX)")
plot_var <- function(v, ylab) ggplot(res, aes(year, .data[[v]], color=model)) +
  geom_line(linewidth=0.5) + facet_wrap(~scenario, scales="free_y") +
  scale_color_manual(values=c(GE1="grey40", revised="firebrick")) +
  labs(title=ylab, x=NULL, y=NULL, color=NULL) + theme_bw(base_size=9) + theme(legend.position="bottom")
for (v in names(vars)) ggsave(file.path(outdir, paste0("cmp_", v, ".png")),
  plot_var(v, vars[[v]]), width=9, height=3.2, dpi=150)

message("\nOK -> pasta '", outdir, "/'")
