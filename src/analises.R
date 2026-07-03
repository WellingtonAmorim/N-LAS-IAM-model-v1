# =============================================================================
# MODELO BOP-CONSTRAINED + CLIMA K+S/LSD
# Arquivo: src/analises.R
# Conteudo: Motor Monte Carlo, estatisticas de simulacao, diagnosticos
# =============================================================================

# =============================================================================
# SIMULACAO MONTE CARLO
# =============================================================================

#' Executa N_mc simulacoes estocasticas para um cenario
#' @param scenario lista de parametros do cenario
#' @param N_mc numero de rodadas Monte Carlo
#' @param Tsim periodos de simulacao
#' @param ... argumentos adicionais passados a simulate_model()
#' @return lista com: runs (lista de data.frames), summary (estatisticas)
run_monte_carlo <- function(scenario, N_mc = 500, Tsim = 600, ...) {
  message(sprintf("  MC [%s]: %d rodadas, Tsim=%d ...", scenario$name, N_mc, Tsim))

  runs <- vector("list", N_mc)
  for (mc in seq_len(N_mc)) {
    runs[[mc]] <- simulate_model(scenario, Tsim = Tsim, seed = mc, ...)
  }

  message(sprintf("  MC [%s]: concluido.", scenario$name))
  list(
    scenario = scenario,
    N_mc     = N_mc,
    Tsim     = Tsim,
    runs     = runs
  )
}

# =============================================================================
# ESTATISTICAS DE MONTE CARLO
# =============================================================================

#' Extrai uma variavel de todas as rodadas MC como matriz (Tsim x N_mc)
#' @param mc_result resultado de run_monte_carlo()
#' @param varname nome da variavel
#' @return matriz Tsim x N_mc
mc_extract <- function(mc_result, varname) {
  N_mc <- mc_result$N_mc
  Tsim <- mc_result$Tsim
  mat  <- matrix(NA_real_, nrow = Tsim, ncol = N_mc)
  for (mc in seq_len(N_mc)) {
    mat[, mc] <- mc_result$runs[[mc]][[varname]]
  }
  mat
}

#' Calcula estatisticas resumo para uma variavel ao longo das rodadas MC
#' @param mc_result resultado de run_monte_carlo()
#' @param varname nome da variavel
#' @param probs quantis a calcular (default: 5%, 25%, 50%, 75%, 95%)
#' @return data.frame com year, mean, sd, mediana, quantis
mc_summary_var <- function(mc_result, varname,
                           probs = c(0.05, 0.25, 0.50, 0.75, 0.95)) {
  mat  <- mc_extract(mc_result, varname)
  year <- mc_result$runs[[1]]$year

  avg <- rowMeans(mat, na.rm = TRUE)
  sdev <- apply(mat, 1, sd, na.rm = TRUE)
  quants <- t(apply(mat, 1, quantile, probs = probs, na.rm = TRUE))

  df <- data.frame(
    year     = year,
    mean     = avg,
    sd       = sdev
  )
  colnames(quants) <- paste0("q", gsub("\\.", "", formatC(probs * 100, width = 2, flag = "0")))
  cbind(df, as.data.frame(quants))
}

#' Calcula estatisticas resumo para multiplas variaveis
#' @param mc_result resultado de run_monte_carlo()
#' @param varnames vetor de nomes de variaveis
#' @return lista nomeada de data.frames
mc_summary_all <- function(mc_result, varnames) {
  stats <- setNames(
    lapply(varnames, function(v) mc_summary_var(mc_result, v)),
    varnames
  )
  stats
}

# =============================================================================
# DIAGNOSTICOS DE CONVERGENCIA
# =============================================================================

#' Calcula media movel acumulada (running mean) para diagnostico de convergencia
#' @param mc_result resultado de run_monte_carlo()
#' @param varname nome da variavel
#' @param t_eval periodo em que avaliar a convergencia
#' @return data.frame com n_runs e running_mean
mc_convergence <- function(mc_result, varname, t_eval = NULL) {
  mat <- mc_extract(mc_result, varname)
  if (is.null(t_eval)) t_eval <- nrow(mat)

  vals <- mat[t_eval, ]
  N    <- length(vals)
  running_mean <- cumsum(vals) / seq_len(N)
  running_sd   <- sapply(seq_len(N), function(k) {
    if (k < 2) return(NA_real_)
    sd(vals[1:k])
  })

  data.frame(
    n_runs       = seq_len(N),
    running_mean = running_mean,
    running_sd   = running_sd
  )
}

# =============================================================================
# PROBABILIDADES DE LIMIAR (threshold exceedance)
# =============================================================================

#' Calcula a probabilidade de exceder um limiar ao longo do tempo
#' @param mc_result resultado de run_monte_carlo()
#' @param varname nome da variavel
#' @param threshold valor limiar
#' @param above TRUE = P(var > threshold), FALSE = P(var < threshold)
#' @return data.frame com year e prob
mc_threshold_prob <- function(mc_result, varname, threshold, above = TRUE) {
  mat  <- mc_extract(mc_result, varname)
  year <- mc_result$runs[[1]]$year

  if (above) {
    prob <- rowMeans(mat > threshold, na.rm = TRUE)
  } else {
    prob <- rowMeans(mat < threshold, na.rm = TRUE)
  }

  data.frame(year = year, prob = prob)
}

# =============================================================================
# TABELA-RESUMO TERMINAL (valores no ultimo periodo)
# =============================================================================

#' Cria tabela de estatisticas terminais para multiplos cenarios MC
#' @param mc_list lista de resultados run_monte_carlo (um por cenario)
#' @param varnames variaveis a reportar
#' @return data.frame formatado
mc_terminal_table <- function(mc_list, varnames) {
  rows <- list()
  for (res in mc_list) {
    Tsim <- res$Tsim
    row  <- c(Scenario = res$scenario$name, N_mc = res$N_mc)
    for (v in varnames) {
      mat <- mc_extract(res, v)
      vals <- mat[Tsim, ]
      row[paste0(v, "_mean")]   <- mean(vals, na.rm = TRUE)
      row[paste0(v, "_median")] <- median(vals, na.rm = TRUE)
      row[paste0(v, "_sd")]     <- sd(vals, na.rm = TRUE)
      row[paste0(v, "_q05")]    <- quantile(vals, 0.05, na.rm = TRUE)
      row[paste0(v, "_q95")]    <- quantile(vals, 0.95, na.rm = TRUE)
    }
    rows[[length(rows) + 1]] <- row
  }
  do.call(rbind, lapply(rows, function(r) as.data.frame(t(r), stringsAsFactors = FALSE)))
}

# =============================================================================
# CORRELACAO ENTRE COMPONENTES ESTOCASTICOS E RESULTADOS
# =============================================================================

#' Calcula correlacao entre chi_z (parametro estocastico por run) e
#' resultados terminais para um cenario
#' @param mc_result resultado de run_monte_carlo()
#' @param outcome_vars variaveis de resultado a correlacionar
#' @return data.frame de correlacoes
mc_stochastic_corr <- function(mc_result, outcome_vars) {
  Tsim   <- mc_result$Tsim
  chi_z  <- sapply(mc_result$runs, function(r) r$chi_z[1])

  corrs <- sapply(outcome_vars, function(v) {
    mat <- mc_extract(mc_result, v)
    cor(chi_z, mat[Tsim, ], use = "complete.obs")
  })

  data.frame(variable = outcome_vars, corr_chi_z = corrs, row.names = NULL)
}

# =============================================================================
# ESTATISTICAS COMPARATIVAS ENTRE CENARIOS (inspirado em KS-aggregates.R)
# =============================================================================

#' Estatisticas de crescimento para variaveis-chave de um cenario MC
#' Calcula: media, desvio-padrao, CV, assimetria, curtose, min, max, mediana
#' @param mc_result resultado de run_monte_carlo()
#' @param varnames vetor de nomes de variaveis
#' @param warmup periodos iniciais a descartar (default: 12 ~ 1 ano)
#' @param labels nomes legiveis das variaveis (opcional)
#' @return data.frame com estatisticas
mc_growth_stats <- function(mc_result, varnames,
                            warmup = 12, labels = NULL) {
  Tsim <- mc_result$Tsim
  mask <- (warmup + 1):Tsim
  if (is.null(labels)) labels <- varnames

  rows <- lapply(seq_along(varnames), function(j) {
    mat <- mc_extract(mc_result, varnames[j])
    vals <- as.vector(mat[mask, ])
    vals <- vals[is.finite(vals)]
    n <- length(vals)
    m <- mean(vals)
    s <- sd(vals)
    skew <- if (n > 2) (sum((vals - m)^3) / n) / s^3 else NA
    kurt <- if (n > 3) (sum((vals - m)^4) / n) / s^4 - 3 else NA
    data.frame(
      Variable = labels[j],
      Mean     = m,
      SD       = s,
      CV       = if (abs(m) > 1e-12) s / abs(m) else NA,
      Skewness = skew,
      Kurtosis = kurt,
      Min      = min(vals),
      Q05      = quantile(vals, 0.05),
      Median   = median(vals),
      Q95      = quantile(vals, 0.95),
      Max      = max(vals),
      stringsAsFactors = FALSE, row.names = NULL
    )
  })
  do.call(rbind, rows)
}

#' Teste de Welch (t-test) comparando valores terminais entre dois cenarios MC
#' @param mc_a resultado MC cenario A
#' @param mc_b resultado MC cenario B
#' @param varnames variaveis a comparar
#' @param labels nomes legiveis (opcional)
#' @return data.frame com diferenca de medias, estatistica t, p-valor
mc_welch_test <- function(mc_a, mc_b, varnames, labels = NULL) {
  if (is.null(labels)) labels <- varnames
  Ta <- mc_a$Tsim; Tb <- mc_b$Tsim

  rows <- lapply(seq_along(varnames), function(j) {
    va <- mc_extract(mc_a, varnames[j])[Ta, ]
    vb <- mc_extract(mc_b, varnames[j])[Tb, ]
    va <- va[is.finite(va)]; vb <- vb[is.finite(vb)]
    tt <- tryCatch(t.test(va, vb), error = function(e) NULL)
    if (is.null(tt)) {
      return(data.frame(Variable = labels[j], Mean_A = mean(va), Mean_B = mean(vb),
                        Diff = NA, t_stat = NA, p_value = NA, Signif = "",
                        stringsAsFactors = FALSE, row.names = NULL))
    }
    pv <- tt$p.value
    sig <- ifelse(pv < 0.001, "***", ifelse(pv < 0.01, "**",
                  ifelse(pv < 0.05, "*", ifelse(pv < 0.10, ".", ""))))
    data.frame(
      Variable = labels[j],
      Mean_A   = mean(va),
      Mean_B   = mean(vb),
      Diff     = mean(vb) - mean(va),
      t_stat   = tt$statistic,
      p_value  = pv,
      Signif   = sig,
      stringsAsFactors = FALSE, row.names = NULL
    )
  })
  do.call(rbind, rows)
}

#' Teste de Kolmogorov-Smirnov comparando distribuicoes terminais
#' @param mc_a resultado MC cenario A
#' @param mc_b resultado MC cenario B
#' @param varnames variaveis a comparar
#' @param labels nomes legiveis (opcional)
#' @return data.frame com estatistica KS e p-valor
mc_ks_test <- function(mc_a, mc_b, varnames, labels = NULL) {
  if (is.null(labels)) labels <- varnames
  Ta <- mc_a$Tsim; Tb <- mc_b$Tsim

  rows <- lapply(seq_along(varnames), function(j) {
    va <- mc_extract(mc_a, varnames[j])[Ta, ]
    vb <- mc_extract(mc_b, varnames[j])[Tb, ]
    va <- va[is.finite(va)]; vb <- vb[is.finite(vb)]
    ks <- tryCatch(ks.test(va, vb), error = function(e) NULL)
    if (is.null(ks)) {
      return(data.frame(Variable = labels[j], D_stat = NA, p_value = NA,
                        Signif = "", stringsAsFactors = FALSE, row.names = NULL))
    }
    pv <- ks$p.value
    sig <- ifelse(pv < 0.001, "***", ifelse(pv < 0.01, "**",
                  ifelse(pv < 0.05, "*", ifelse(pv < 0.10, ".", ""))))
    data.frame(
      Variable = labels[j],
      D_stat   = ks$statistic,
      p_value  = pv,
      Signif   = sig,
      stringsAsFactors = FALSE, row.names = NULL
    )
  })
  do.call(rbind, rows)
}

#' Tabela comparativa multi-cenario (inspirada em energy transition table do KS)
#' Compara medias temporais e valores terminais entre cenarios
#' @param mc_list lista nomeada de resultados MC
#' @param varnames variaveis a reportar
#' @param labels nomes legiveis (opcional)
#' @param warmup periodos a descartar
#' @return data.frame com medias temporais e valores terminais por cenario
mc_comparison_table <- function(mc_list, varnames, labels = NULL, warmup = 12) {
  if (is.null(labels)) labels <- varnames
  scn_names <- names(mc_list)

  # Bloco 1: medias temporais (media sobre runs e periodos)
  # Bloco 2: valores terminais (media sobre runs no ultimo periodo)
  result <- list()
  for (scn in scn_names) {
    mc <- mc_list[[scn]]
    Tsim <- mc$Tsim; mask <- (warmup + 1):Tsim
    N_mc <- mc$N_mc
    col_avg <- numeric(length(varnames))
    col_end <- numeric(length(varnames))
    col_sd  <- numeric(length(varnames))
    for (j in seq_along(varnames)) {
      mat <- mc_extract(mc, varnames[j])
      # media temporal: media(media por run nos periodos)
      col_avg[j] <- mean(mat[mask, ], na.rm = TRUE)
      # terminal: media cross-section no ultimo periodo
      col_end[j] <- mean(mat[Tsim, ], na.rm = TRUE)
      # sd terminal
      col_sd[j]  <- sd(mat[Tsim, ], na.rm = TRUE)
    }
    result[[paste0(scn, "_avg")]] <- col_avg
    result[[paste0(scn, "_end")]] <- col_end
    result[[paste0(scn, "_sd")]]  <- col_sd
  }

  df <- data.frame(Variable = labels, stringsAsFactors = FALSE)
  for (nm in names(result)) df[[nm]] <- result[[nm]]
  df
}

#' Correlacao cruzada entre variaveis terminais de um cenario MC
#' @param mc_result resultado MC
#' @param varnames variaveis a correlacionar
#' @param labels nomes legiveis (opcional)
#' @return matriz de correlacao
mc_cross_correlation <- function(mc_result, varnames, labels = NULL) {
  if (is.null(labels)) labels <- varnames
  Tsim <- mc_result$Tsim
  mat_vals <- sapply(varnames, function(v) {
    mc_extract(mc_result, v)[Tsim, ]
  })
  colnames(mat_vals) <- labels
  # Remover variaveis com variancia zero (deterministicas)
  sds <- apply(mat_vals, 2, sd, na.rm = TRUE)
  keep <- which(sds > 1e-12)
  if (length(keep) < 2) return(matrix(NA, length(labels), length(labels),
                                       dimnames = list(labels, labels)))
  sub <- mat_vals[, keep, drop = FALSE]
  cc <- cor(sub, use = "pairwise.complete.obs")
  # Expandir para a dimensao original com NAs
  full <- matrix(NA, length(labels), length(labels),
                 dimnames = list(labels, labels))
  full[keep, keep] <- cc
  full
}

#' Formata, imprime e salva todas as estatisticas comparativas
#' @param mc_list lista nomeada de resultados MC (ex: list("Baseline"=mc_bl, "Green policy"=mc_gp))
#' @param varnames variaveis a analisar
#' @param labels nomes legiveis (opcional)
#' @param warmup periodos a descartar
#' @param digits digitos significativos
#' @param save_dir diretorio para salvar CSVs (NULL = nao salva)
mc_print_comparison <- function(mc_list, varnames, labels = NULL,
                                warmup = 12, digits = 4,
                                save_dir = NULL) {
  if (is.null(labels)) labels <- varnames
  scn_names <- names(mc_list)

  # --- Computar todas as tabelas ---
  gs_list <- setNames(
    lapply(scn_names, function(s)
      mc_growth_stats(mc_list[[s]], varnames, warmup, labels)),
    scn_names)

  ct <- mc_comparison_table(mc_list, varnames, labels = labels, warmup = warmup)

  wt <- ks <- NULL
  if (length(scn_names) >= 2) {
    wt <- mc_welch_test(mc_list[[1]], mc_list[[2]], varnames, labels = labels)
    ks <- mc_ks_test(mc_list[[1]], mc_list[[2]], varnames, labels = labels)
  }

  cc_list <- setNames(
    lapply(scn_names, function(s)
      mc_cross_correlation(mc_list[[s]], varnames, labels)),
    scn_names)

  # --- Imprimir no console ---
  message("\n", paste(rep("=", 70), collapse = ""))
  message("TABELA 1: Estatisticas de crescimento por cenario")
  message(paste(rep("=", 70), collapse = ""))
  for (scn in scn_names) {
    message(sprintf("\n--- %s (N_mc = %d) ---", scn, mc_list[[scn]]$N_mc))
    print(gs_list[[scn]], digits = digits, row.names = FALSE)
  }

  message("\n", paste(rep("=", 70), collapse = ""))
  message("TABELA 2: Comparacao entre cenarios (medias temporais e terminais)")
  message(paste(rep("=", 70), collapse = ""))
  print(ct, digits = digits, row.names = FALSE)

  if (!is.null(wt)) {
    message("\n", paste(rep("=", 70), collapse = ""))
    message(sprintf("TABELA 3: Teste de Welch — %s vs %s (valores terminais)",
                    scn_names[1], scn_names[2]))
    message(paste(rep("=", 70), collapse = ""))
    print(wt, digits = digits, row.names = FALSE)

    message("\n", paste(rep("=", 70), collapse = ""))
    message(sprintf("TABELA 4: Teste KS — %s vs %s (distribuicoes terminais)",
                    scn_names[1], scn_names[2]))
    message(paste(rep("=", 70), collapse = ""))
    print(ks, digits = digits, row.names = FALSE)
  }

  message("\n", paste(rep("=", 70), collapse = ""))
  message("TABELA 5: Correlacao cruzada terminal por cenario")
  message(paste(rep("=", 70), collapse = ""))
  for (scn in scn_names) {
    message(sprintf("\n--- %s ---", scn))
    print(round(cc_list[[scn]], digits), row.names = TRUE)
  }

  # --- Salvar CSVs ---
  if (!is.null(save_dir)) {
    if (!dir.exists(save_dir)) dir.create(save_dir, recursive = TRUE)

    for (scn in scn_names) {
      fname <- file.path(save_dir, paste0("tab1_growth_stats_",
                         gsub("[^A-Za-z0-9]", "_", scn), ".csv"))
      write.csv(gs_list[[scn]], fname, row.names = FALSE)
    }
    write.csv(ct, file.path(save_dir, "tab2_comparison.csv"), row.names = FALSE)

    if (!is.null(wt)) {
      write.csv(wt, file.path(save_dir, "tab3_welch_test.csv"), row.names = FALSE)
      write.csv(ks, file.path(save_dir, "tab4_ks_test.csv"), row.names = FALSE)
    }

    for (scn in scn_names) {
      fname <- file.path(save_dir, paste0("tab5_cross_corr_",
                         gsub("[^A-Za-z0-9]", "_", scn), ".csv"))
      write.csv(round(cc_list[[scn]], digits), fname)
    }

    message(sprintf("\n=== Tabelas salvas em: %s/ ===", save_dir))
  }

  # --- Retorno invisivel ---
  invisible(list(
    growth_stats = gs_list,
    comparison   = ct,
    welch        = wt,
    ks           = ks,
    cross_corr   = cc_list
  ))
}

# =============================================================================
# NOVAS ESTATISTICAS — Padrao IAM papers (Ecol.Econ. / DSK conventions)
# =============================================================================

#' Tabela formatada de distribuicoes terminais para o paper
#' Formato: Variable | Scenario | Mean | SD | Median | Q05 | Q95 | P(threshold)
#' @param mc_list lista nomeada de resultados MC
#' @param varnames variaveis a reportar
#' @param labels nomes legiveis
#' @param thresholds lista nomeada de limiares (ex: list(T_atm=2.0, ye=0))
#' @param thresh_above lista nomeada de direcoes (TRUE=acima, FALSE=abaixo)
mc_paper_table <- function(mc_list, varnames, labels = NULL,
                           thresholds = NULL, thresh_above = NULL) {
  if (is.null(labels)) labels <- varnames
  scn_names <- names(mc_list)

  rows <- list()
  for (scn in scn_names) {
    mc <- mc_list[[scn]]
    Tsim <- mc$Tsim
    for (j in seq_along(varnames)) {
      mat <- mc_extract(mc, varnames[j])
      vals <- mat[Tsim, ]
      vals <- vals[is.finite(vals)]

      p_thresh <- NA
      if (!is.null(thresholds) && varnames[j] %in% names(thresholds)) {
        thr <- thresholds[[varnames[j]]]
        above <- if (!is.null(thresh_above)) thresh_above[[varnames[j]]] else TRUE
        if (above) {
          p_thresh <- mean(vals > thr, na.rm = TRUE)
        } else {
          p_thresh <- mean(vals < thr, na.rm = TRUE)
        }
      }

      rows[[length(rows) + 1]] <- data.frame(
        Scenario    = scn,
        Variable    = labels[j],
        Mean        = mean(vals),
        SD          = sd(vals),
        Median      = median(vals),
        Q05         = quantile(vals, 0.05),
        Q95         = quantile(vals, 0.95),
        P_threshold = p_thresh,
        stringsAsFactors = FALSE, row.names = NULL
      )
    }
  }
  do.call(rbind, rows)
}

#' Effect size (Cohen's d) entre dois cenarios MC
#' @param mc_a resultado MC cenario A
#' @param mc_b resultado MC cenario B
#' @param varnames variaveis a comparar
#' @param labels nomes legiveis
mc_effect_size <- function(mc_a, mc_b, varnames, labels = NULL) {
  if (is.null(labels)) labels <- varnames
  Ta <- mc_a$Tsim; Tb <- mc_b$Tsim

  rows <- lapply(seq_along(varnames), function(j) {
    va <- mc_extract(mc_a, varnames[j])[Ta, ]
    vb <- mc_extract(mc_b, varnames[j])[Tb, ]
    va <- va[is.finite(va)]; vb <- vb[is.finite(vb)]

    # Pooled SD
    s_pool <- sqrt(((length(va) - 1) * var(va) + (length(vb) - 1) * var(vb)) /
                     (length(va) + length(vb) - 2))
    d <- if (s_pool > 1e-12) (mean(vb) - mean(va)) / s_pool else NA

    data.frame(
      Variable    = labels[j],
      Mean_A      = mean(va),
      Mean_B      = mean(vb),
      Diff        = mean(vb) - mean(va),
      Pooled_SD   = s_pool,
      Cohens_d    = d,
      Magnitude   = if (is.na(d)) "" else
                    if (abs(d) < 0.2) "negligible" else
                    if (abs(d) < 0.5) "small" else
                    if (abs(d) < 0.8) "medium" else "large",
      stringsAsFactors = FALSE, row.names = NULL
    )
  })
  do.call(rbind, rows)
}

#' Climate trap test: correlacao entre D_phys, EMBI e ye terminais
#' Testa se o canal dano->risco->crescimento e estatisticamente significativo
mc_climate_trap_test <- function(mc_result, label = "Scenario") {
  Tsim <- mc_result$Tsim
  d_phys <- mc_extract(mc_result, "D_phys")[Tsim, ]
  embi   <- mc_extract(mc_result, "embi")[Tsim, ]
  ye     <- mc_extract(mc_result, "ye")[Tsim, ]

  # Correlacoes
  cor_de <- cor.test(d_phys, embi, method = "pearson")
  cor_ey <- cor.test(embi, ye, method = "pearson")
  cor_dy <- cor.test(d_phys, ye, method = "pearson")

  data.frame(
    Scenario   = label,
    Pair       = c("D_phys vs EMBI", "EMBI vs ye", "D_phys vs ye"),
    Pearson_r  = c(cor_de$estimate, cor_ey$estimate, cor_dy$estimate),
    p_value    = c(cor_de$p.value, cor_ey$p.value, cor_dy$p.value),
    CI_lower   = c(cor_de$conf.int[1], cor_ey$conf.int[1], cor_dy$conf.int[1]),
    CI_upper   = c(cor_de$conf.int[2], cor_ey$conf.int[2], cor_dy$conf.int[2]),
    Signif     = sapply(c(cor_de$p.value, cor_ey$p.value, cor_dy$p.value), function(pv)
      ifelse(pv < 0.001, "***", ifelse(pv < 0.01, "**",
             ifelse(pv < 0.05, "*", ifelse(pv < 0.10, ".", ""))))),
    stringsAsFactors = FALSE, row.names = NULL
  )
}

#' Imprime e salva a tabela formatada para o paper
mc_print_paper_results <- function(mc_list, save_dir = NULL) {
  scn_names <- names(mc_list)

  # Variaveis e limiares para o paper
  paper_vars   <- c("ye", "T_atm", "embi", "eps", "D_phys", "Omega_clim",
                    "OSIN", "gn", "theta")
  paper_labels <- c("Effective growth", "Temperature", "EMBI",
                    "Export elasticity", "Physical damage", "Omega",
                    "Original sin", "Emission growth", "Green share")
  thresholds   <- list(T_atm = 2.0, ye = 0, embi = 0.10, Omega_clim = 0.95)
  thresh_above <- list(T_atm = TRUE, ye = FALSE, embi = TRUE, Omega_clim = FALSE)

  # Tabela principal
  paper_tbl <- mc_paper_table(mc_list, paper_vars, paper_labels,
                              thresholds, thresh_above)

  message("\n", paste(rep("=", 80), collapse = ""))
  message("TABLE FOR PAPER: Terminal distributions by scenario")
  message(paste(rep("=", 80), collapse = ""))
  print(paper_tbl, digits = 4, row.names = FALSE)

  # Effect sizes
  if (length(scn_names) >= 2) {
    es <- mc_effect_size(mc_list[[1]], mc_list[[2]], paper_vars, paper_labels)
    message("\n", paste(rep("=", 80), collapse = ""))
    message(sprintf("EFFECT SIZES (Cohen's d): %s vs %s", scn_names[1], scn_names[2]))
    message(paste(rep("=", 80), collapse = ""))
    print(es, digits = 4, row.names = FALSE)

    # Climate trap test
    message("\n", paste(rep("=", 80), collapse = ""))
    message("CLIMATE TRAP TEST: correlation D_phys -> EMBI -> ye")
    message(paste(rep("=", 80), collapse = ""))
    for (scn in scn_names) {
      ct <- mc_climate_trap_test(mc_list[[scn]], scn)
      message(sprintf("\n--- %s ---", scn))
      print(ct, digits = 4, row.names = FALSE)
    }
  }

  # Salvar
  if (!is.null(save_dir)) {
    if (!dir.exists(save_dir)) dir.create(save_dir, recursive = TRUE)
    write.csv(paper_tbl,
              file.path(save_dir, "paper_terminal_distributions.csv"),
              row.names = FALSE)
    if (length(scn_names) >= 2) {
      write.csv(es, file.path(save_dir, "paper_effect_sizes.csv"),
                row.names = FALSE)
      ct_all <- do.call(rbind, lapply(scn_names, function(s)
        mc_climate_trap_test(mc_list[[s]], s)))
      write.csv(ct_all, file.path(save_dir, "paper_climate_trap_test.csv"),
                row.names = FALSE)
    }
    message(sprintf("\n=== Paper tables saved to: %s/ ===", save_dir))
  }

  invisible(list(paper_table = paper_tbl,
                 effect_sizes = if (exists("es")) es else NULL))
}
