# =============================================================================
# MODELO BOP-CONSTRAINED + CLIMA K+S/LSD
# Arquivo: src/simulacao.R
# Conteudo: Constantes, parametros, funcoes climaticas, simulador principal
# Referencia: Ecol_Eco_formatted_EcolEcon.docx (todas as equacoes numeradas)
# =============================================================================

# ---- Constantes fisicas (K+S/LSD) ------------------------------------------
GTCGTCO2  <- 3.664    # fator GtCO2 -> GtC
PPMCO2GTC <- 2.13     # 1 ppm CO2 = 2.13 GtC

SEAFAREA  <- 0.708
LANDEQDEP <- 8.4
SEAMDEP   <- 100.0    # camada mista              d_m
SEAD1DEP  <- 300.0    # profunda 1                d_1
SEAD2DEP  <- 300.0    # profunda 2                d_2
SEAD3DEP  <- 1300.0   # profunda 3                d_3
SEAD4DEP  <- 1800.0   # profunda 4                d_4

H2OHCAP   <- 4186.0 * 1000 / (365 * 24 * 60 * 60)
SURFHCAP  <- H2OHCAP * (SEAFAREA * SEAMDEP  + (1 - SEAFAREA) * LANDEQDEP)
SEAD1HCAP <- H2OHCAP * SEAFAREA * SEAD1DEP
SEAD2HCAP <- H2OHCAP * SEAFAREA * SEAD2DEP
SEAD3HCAP <- H2OHCAP * SEAFAREA * SEAD3DEP
SEAD4HCAP <- H2OHCAP * SEAFAREA * SEAD4DEP

safe_log <- function(x) log(pmax(x, 1e-12))

# =============================================================================
# COMPONENTE ECONOMICO: Parametros macroeconomicos
# =============================================================================

# Secao 2.1 — Elasticidades-preco de comercio exterior (Eqs.1-2)
eps_G <- 2.00;  eps_T <- 0.78     # elasticidades-renda export (verde / tradicional)
pi_G  <- 1.85;  pi_T  <- 1.00     # elasticidades-renda import (verde / tradicional)
eta   <- -0.06                     # elasticidade-preco exportacoes
psi   <- -0.57                     # elasticidade-preco importacoes

# Secao 3.2 — Composicao logistica (Eqs.9-10)
theta_max <- 0.5; theta1 <- 1.0; theta2 <- 10.0   # cesta exportadora
vi_max    <- 0.7; vi1    <- 0.2; vi2    <- 10.0    # cesta importadora

# =====================================================================
# ==== VARIANTE GE1 (1a revisao) — implementacao fiel das equacoes do  ==
#      manuscrito N-LAS-IAM_vf_submission_GE1.docx, p/ COMPARACAO.       ==
#      Difere do simulacao_revised.R (submetido/GE5) em 5 blocos:        ==
#        1) Emissoes Eq.27:  g^n = tau1*y^e - tau2*rdg - tau^pol (sem (1-theta))
#        2) FDI Eq.12.1:     driver y^d (nao y^e)
#        3) Mud.estrutural Eqs.4-5: logistico COM E_t^r (nao removido)
#        4) Cambio Eq.21:    ex_t = lambda1*(y^d_{-1} - y^bp_{-1})
#        5) SEM ancoras:     phi_rd = 0, phi_debt = 0 (introduzidas so no GE4)
#      Fechamento Eq.9 = min(y^bp,y^d), OSIN piecewise /Kd, dividas
#      (1-omega)y^d / theta_D y^d: IGUAIS ao revised (nao mudam).
# =====================================================================
NEW_MODEL <- TRUE   # GE1 e uma variante da estrutura revisada (min-closure, dividas novas, OSIN piecewise)

lambda1 <- -0.015   # coef do cambio Eq.21 GE1: ex_t = lambda1*(yd-ybp), lambda1<0
lambda2 <- -0.331; lambda3 <-  0.113  # legado (old et), sem uso no ext
lambda4 <- -0.730; lambda5 <-  0.300
pd_bar  <-  0.0;   pf_bar  <-  0.000

# Secao 4.1-4.2 — Capitais: portfolio e IED (Eqs.14-19)
alpha1 <- 0.68; alpha2 <- 0.27; alpha3 <- 0.37; alpha4 <- 0.16

# Secao 3.3 — I&D verde (Eq.12)
beta0 <- 0.95; beta1 <- 4.0
phi_rd <- 0.0    # GE1: SEM ancora R&D/PIB (a ancoragem R2.3 so entrou no GE4)

# Secao 6.1 — Demanda domestica (Eqs.31-32)
beta2 <- 0.01; beta3 <- 0.03
rho   <- 0.50

# Secao 4.3 — Divida e original sin (Eqs.20-23)
sigma_debt <- 0.50  # (modelo antigo) fracao do portfolio p/ divida domestica
omega   <- 0.50   # Eq.17.3: preferencia por divida em moeda domestica (0<omega<1) [CALIBRAR: R1.5/R2.5]
theta_D <- 0.50   # Eq.17.5: pass-through do crescimento da demanda p/ divida domestica [CALIBRAR]
phi_debt <- 0.0   # GE1: SEM ancora de divida/PIB (a ancoragem R2.3/R1.3 so entrou no GE4)
mu1   <- 0.80         # rollover juros divida externa (NEW, Eq.20)
mu2   <- 0.15         # rollover juros divida domestica (Eq.21): 15% capitalizado, 85% pago

# Secao 6.3 — Juros: regra de paridade coberta (Eq.36, NEW)
mu3   <- 0.0          # premio sobre paridade: i = (1+mu3)*i* + EMBI

# Secao 4.4 — EMBI / risco soberano (Eqs.24-25)
phi0 <- 0.01; phi1 <- 0.05; phi2 <- 0.02; phi3 <- 0.01
phi4 <- 0.50   # peso do canal climatico no EMBI

# Secao 7.1 — Emissoes domesticas (Eqs.37-39)
tau1 <- if (NEW_MODEL) 0.427 else 0.32; tau2 <- 0.46   # 0.427=0.32/(1-theta_min) preserva baseline [R1.2.g]
z_ext_base <- 0.02

# =============================================================================
# COMPONENTE AMBIENTAL: Parametros climaticos e estocasticos
# =============================================================================

# Secao 8.7 — Danos fisicos estocasticos (Eq.72, NEW)
d0      <- 0.0      # dano-base (quando temperatura estavel)
d1_dam  <- 0.5      # sensibilidade ao aquecimento (Delta Tm)
sigma_d <- 0.002    # desvio-padrao do choque de dano

# Secao 7.1 — Politica de emissoes estocastica (Eqs.38-39, NEW)
sigma_tau <- 0.0005  # desvio-padrao do choque de politica

# Secao 7.2 — Incerteza no choque externo (Eq.43, NEW)
# sigma_z definido por cenario (tipicamente 0.10)

# Secao 8 — Caixa climatica K+S/LSD
clim_par_defaults <- function(tScale = 12, M0_ppm = 420, Mpre_ppm = 278) {
  list(
    tScale  = tScale,
    Ca0pre  = Mpre_ppm * PPMCO2GTC,
    Ca0     = M0_ppm   * PPMCO2GTC,
    Td0     = 0.2,
    gammaA  = 5.35,
    alphaA  = 3.0,
    Cm0pre  = 9.0,
    NPP0pre = 60.0,
    betaC1  = 0.35, betaC2 = 0.12, betaC3 = 2.0,
    betaT1  = 0.01, betaT2 = 0.01,
    phiA    = 0.30,
    tauBa   = 10.0,
    tauSa   = 40.0,
    xiA0    = 10.0,
    deltaA  = 0.0,
    tMmix   = 1.0,
    kEddy   = 3000.0,
    hTr     = 0.03
  )
}

# Inicializacao de estado climatico
initClimate_KS <- function(par) {
  with(par, {
    Tm0   <- gammaA * safe_log(Ca0 / Ca0pre) / (1 + gammaA * log(2) / alphaA)
    denom <- 1/SEAD1DEP + 1/SEAD2DEP + 1/SEAD3DEP + 1/SEAD4DEP
    Td10  <- Tm0 - (Tm0 - Td0) * (1/SEAD1DEP) / denom
    Td20  <- Td10 - (Tm0 - Td0) * (1/SEAD2DEP) / denom
    Td30  <- Td20 - (Tm0 - Td0) * (1/SEAD3DEP) / denom
    Td40  <- Td0

    xiA_init <- xiA0 + deltaA * safe_log(Ca0 / Ca0pre)
    Cm0 <- Cm0pre * SEAMDEP * (1 - betaT2 * Tm0) * (Ca0 / Ca0pre)^(1 / xiA_init)

    Cb0 <- tauBa * NPP0pre *
      (1 + betaC1 * safe_log(Ca0 / Ca0pre)) *
      (1 - betaC2 * pmax(0, (Ca0 / Ca0pre) / betaC3 - 1)) *
      (1 - betaT1 * Tm0)

    Cs0  <- phiA * tauSa * Cb0 / tauBa
    Cd10 <- Cm0  * SEAD1DEP / SEAMDEP
    Cd20 <- Cd10 * SEAD2DEP / SEAD1DEP
    Cd30 <- Cd20 * SEAD3DEP / SEAD2DEP
    Cd40 <- Cd30 * SEAD4DEP / SEAD3DEP

    Hm0  <- Tm0  * SURFHCAP  * tScale
    Hd10 <- Td10 * SEAD1HCAP * tScale
    Hd20 <- Td20 * SEAD2HCAP * tScale
    Hd30 <- Td30 * SEAD3HCAP * tScale
    Hd40 <- Td40 * SEAD4HCAP * tScale

    list(Ca=Ca0, Cb=Cb0, Cs=Cs0, Cm=Cm0,
         Cd1=Cd10, Cd2=Cd20, Cd3=Cd30, Cd4=Cd40,
         Hm=Hm0, Hd1=Hd10, Hd2=Hd20, Hd3=Hd30, Hd4=Hd40,
         Tm=Tm0, Td1=Td10, Td2=Td20, Td3=Td30, Td4=Td40)
  })
}

# =============================================================================
# Funcoes auxiliares de cenario
# =============================================================================

make_policy_intensity <- function(Tsim, t0, ramp) {
  pol <- rep(0, Tsim)
  if (is.finite(t0)) {
    for (i in seq_len(Tsim)) {
      if      (i < t0)          pol[i] <- 0
      else if (i >= t0 + ramp)  pol[i] <- 1
      else                      pol[i] <- (i - t0) / ramp
    }
  }
  pol
}

make_linear_path <- function(Tsim, base, target, t0, ramp) {
  x <- rep(base, Tsim)
  if (is.finite(t0)) {
    for (i in seq_len(Tsim)) {
      if      (i < t0)          x[i] <- base
      else if (i >= t0 + ramp)  x[i] <- target
      else                      x[i] <- base + (target - base) * ((i - t0) / ramp)
    }
  }
  x
}

# =============================================================================
# SIMULADOR PRINCIPAL
# Integra componentes economico + ambiental + estocastico
# =============================================================================

simulate_model <- function(
    scenario,
    Tsim        = 600,
    share_dev0  = 0.15,
    N_world0    = 40.0,
    M0          = 420.0,
    M_pre       = 278.0,
    B0          = 20000,
    tScale_clim = 12,
    start_year  = 2025,
    seed        = NULL,
    param_overrides = list()   # SA: override any parameter by name
) {
  # --- Reproducibilidade estocastica ---
  if (!is.null(seed)) set.seed(seed)

  # --- Parametros de dano climatico parametrizaveis por cenario ---
  # Permite testar impacto do dano sobre original sin
  scn_d0      <- if (!is.null(scenario$d0))      scenario$d0      else d0
  scn_d1_dam  <- if (!is.null(scenario$d1_dam))  scenario$d1_dam  else d1_dam
  scn_sigma_d <- if (!is.null(scenario$sigma_d)) scenario$sigma_d else sigma_d
  scn_phi4    <- if (!is.null(scenario$phi4))    scenario$phi4    else phi4

  # --- Pre-gerar choques estocasticos (Eqs.39, 72, 43) ---
  eps_damage <- rnorm(Tsim, 0, scn_sigma_d)   # choque de dano por periodo
  eps_policy <- rnorm(Tsim, 0, sigma_tau)      # choque de politica por periodo
  chi_z_draw <- rnorm(1, 0, scenario$sigma_z)  # incerteza parametrica (1x por MC run)

  # --- Caminhos de politica e emissoes globais ---
  pol        <- make_policy_intensity(Tsim, scenario$t_policy, scenario$ramp)
  g_world    <- make_linear_path(Tsim, scenario$g_world_base,
                                 scenario$g_world_target,
                                 scenario$t_policy, scenario$ramp)

  # --- Caminhos exogenos ---
  z_ext_path <- z_ext_base - chi_z_draw * (g_world - scenario$g_world_target)
  pft_vec    <- rep(pf_bar, Tsim)

  # =========================================================================
  # COMPONENTE ECONOMICO: vetores de estado macro
  # =========================================================================
  et <- pdt <- epsilon <- pi_v <- theta <- vi <- rdg <-
    ye <- ydt <- ct_rate <- numeric(Tsim)
  RD_lvl <- numeric(Tsim)   # nivel de R&D (p/ ancoragem R&D/PIB) [R2.3]
  PORT <- FDI <- port <- fdi <- embi <- OSIN <- osin <- gn <- numeric(Tsim)
  it <- it_star <- gi <- gi_star <- numeric(Tsim)
  Yt <- K <- Kd <- Kfdi <- Er <- Ex <- E <- R <- xt <- ybt <- numeric(Tsim)
  ExDebtRes <- InDebt <- C_cap <- numeric(Tsim)
  KY_ratio <- InDebtY_ratio <- EY_ratio <- numeric(Tsim)
  tau_pol_vec <- numeric(Tsim)

  # =========================================================================
  # COMPONENTE AMBIENTAL: vetores de emissoes e clima
  # =========================================================================
  N_world <- N_dev <- share_dev <- numeric(Tsim)
  Ca <- Cb <- Cs <- Cm <- numeric(Tsim)
  Cd1 <- Cd2 <- Cd3 <- Cd4 <- numeric(Tsim)
  Hm <- Hd1 <- Hd2 <- Hd3 <- Hd4 <- numeric(Tsim)
  Tm <- Td1 <- Td2 <- Td3 <- Td4 <- numeric(Tsim)
  M_co2 <- F_rad <- T_atm <- D_phys <- Omega_clim <- B_carb <- numeric(Tsim)

  # =========================================================================
  # Condicoes iniciais — macro
  # =========================================================================
  Yt[1]        <- 100.0;  K[1]        <- 200.0
  Kfdi[1]      <- 40.0;   Kd[1]       <- K[1] - Kfdi[1]   # split inicial FDI/domestico [CALIBRAR]
  it_star[1]   <- 0.01;   Ex[1]       <- 2.0
  Er[1]        <- 2.0;    FDI[1]      <- 2.0
  PORT[1]      <- 2.0;    ExDebtRes[1]<- 25.0
  InDebt[1]    <- 30.0;   E[1]        <- 15.0
  OSIN[1]      <- 0.6;    fdi[1]      <- 0.005
  gi[1]        <- 0.0;    gi_star[1]  <- 0.0
  rdg[1]       <- 0.0;    ybt[1]      <- 0.02
  RD_lvl[1]    <- 1.0   # intensidade R&D/PIB base = 1 (ancoragem) [R2.3]
  epsilon[1]   <- 1.0;    pi_v[1]     <- 1.3
  theta[1]     <- theta_max/(1+theta1); ye[1] <- ybt[1]   # init p/ Eq.27 e OSIN
  pdt[1]       <- pd_bar; et[1]       <- 0.0

  # gn[1] inicializado consistentemente (Eq.37)
  gn[1] <- tau1 * ye[1] - tau2 * scenario$tau2_factor * rdg[1]   # GE1 Eq.27: tau1*y^e (sem (1-theta))

  # EMBI inicial (Eqs.24-25, incluindo canal climatico)
  embi[1] <- phi0 + phi1 * 0 - phi2 * (epsilon[1] - pi_v[1]) + phi3 * gn[1] + scn_phi4 * D_phys[1]

  # Juros domestico via paridade coberta (Eq.36)
  it[1] <- (1 + mu3) * (it_star[1] + embi[1])

  # Estoques derivados
  C_cap[1]         <- FDI[1] + PORT[1]
  R[1]             <- E[1] + C_cap[1]
  KY_ratio[1]      <- K[1] / Yt[1]
  InDebtY_ratio[1] <- InDebt[1] / Yt[1]
  EY_ratio[1]      <- E[1] / Yt[1]

  # =========================================================================
  # Condicoes iniciais — emissoes
  # =========================================================================
  N_world[1]   <- N_world0
  N_dev[1]     <- share_dev0 * N_world0
  share_dev[1] <- N_dev[1] / N_world[1]

  # =========================================================================
  # Condicoes iniciais — clima
  # =========================================================================
  par_clim <- clim_par_defaults(tScale = tScale_clim, M0_ppm = M0, Mpre_ppm = M_pre)
  st0 <- initClimate_KS(par_clim)

  Ca[1]  <- st0$Ca;  Cb[1]  <- st0$Cb;  Cs[1]  <- st0$Cs;  Cm[1]  <- st0$Cm
  Cd1[1] <- st0$Cd1; Cd2[1] <- st0$Cd2; Cd3[1] <- st0$Cd3; Cd4[1] <- st0$Cd4
  Hm[1]  <- st0$Hm;  Hd1[1] <- st0$Hd1; Hd2[1] <- st0$Hd2
  Hd3[1] <- st0$Hd3; Hd4[1] <- st0$Hd4
  Tm[1]  <- st0$Tm;  Td1[1] <- st0$Td1; Td2[1] <- st0$Td2
  Td3[1] <- st0$Td3; Td4[1] <- st0$Td4

  M_co2[1]      <- Ca[1] / PPMCO2GTC
  F_rad[1]      <- par_clim$gammaA * safe_log(Ca[1] / par_clim$Ca0pre)
  T_atm[1]      <- Tm[1]
  D_phys[1]     <- scn_d0 + eps_damage[1]   # dano inicial (Eq.72 com DeltaTm=0)
  Omega_clim[1] <- 1 / (1 + pmax(D_phys[1], 0))
  B_carb[1]     <- B0

  # Extrair parametros climaticos para o loop
  tScale  <- par_clim$tScale;  Ca0pre  <- par_clim$Ca0pre
  gammaA  <- par_clim$gammaA;  alphaA  <- par_clim$alphaA
  Cm0pre  <- par_clim$Cm0pre;  NPP0pre <- par_clim$NPP0pre
  betaC1  <- par_clim$betaC1;  betaC2  <- par_clim$betaC2;  betaC3 <- par_clim$betaC3
  betaT1  <- par_clim$betaT1;  betaT2  <- par_clim$betaT2
  phiA    <- par_clim$phiA;    tauBa   <- par_clim$tauBa;   tauSa  <- par_clim$tauSa
  xiA0    <- par_clim$xiA0;    deltaA  <- par_clim$deltaA;   tMmix  <- par_clim$tMmix
  kEddy   <- par_clim$kEddy;   hTr     <- par_clim$hTr

  # =========================================================================
  # SA: aplicar overrides de parametros (macro globais + clima locais)
  # =========================================================================
  for (nm in names(param_overrides)) {
    assign(nm, param_overrides[[nm]])
  }

  # =========================================================================
  # LOOP PRINCIPAL
  # =========================================================================
  for (i in 2:Tsim) {

    # =======================================================================
    # [A] EXOGENO: emissoes globais e juros externos (Eqs.41-42)
    # =======================================================================
    N_world[i]   <- pmax(1e-12, N_world[i-1] * (1 + g_world[i]))          # Eq.41
    it_star[i]   <- it_star[1]   # taxa externa constante (cenario-base)
    gi_star[i]   <- (it_star[i] - it_star[i-1]) / pmax(it_star[i-1], 1e-12)

    # =======================================================================
    # [B] COMPONENTE AMBIENTAL: ciclo de carbono (Eqs.44-63)
    # =======================================================================
    EmCa_step <- N_world[i] / (GTCGTCO2 * tScale)   # Eq.44-45

    CaL  <- pmax(Ca[i-1], 1e-12)
    CmL  <- Cm[i-1];  CbL  <- Cb[i-1];  CsL  <- Cs[i-1]
    Cd1L <- Cd1[i-1]; Cd2L <- Cd2[i-1]; Cd3L <- Cd3[i-1]; Cd4L <- Cd4[i-1]
    TmL  <- Tm[i-1]
    HmL  <- Hm[i-1];  Hd1L <- Hd1[i-1]; Hd2L <- Hd2[i-1]
    Hd3L <- Hd3[i-1]; Hd4L <- Hd4[i-1]

    # Fluxos biosfera e solo (Eqs.47-48)
    DeltaCba <- (1 - phiA) * CbL / (tauBa * tScale)                       # Eq.47a
    DeltaCbs <- phiA * CbL / (tauBa * tScale)                             # Eq.47b
    DeltaCsa <- CsL / (tauSa * tScale)                                    # Eq.48

    # Troca atmosfera-oceano misto (Eqs.49-51)
    xiA_val  <- xiA0 + deltaA * safe_log(CaL / Ca0pre)                    # Eq.49
    CmRef    <- Cm0pre * SEAMDEP * (1 - betaT2 * TmL)                     # Eq.50
    DeltaCam <- (CmRef * (CaL / Ca0pre)^(1 / xiA_val) - CmL) / (tMmix * tScale)  # Eq.51

    # Difusao oceanica (Eqs.52-55)
    DeltaCmd  <- (kEddy / SEAMDEP)  * (CmL/SEAMDEP  - Cd1L/SEAD1DEP) / tScale   # Eq.52
    DeltaCd12 <- (kEddy / SEAD1DEP) * (Cd1L/SEAD1DEP - Cd2L/SEAD2DEP) / tScale  # Eq.53
    DeltaCd23 <- (kEddy / SEAD2DEP) * (Cd2L/SEAD2DEP - Cd3L/SEAD3DEP) / tScale  # Eq.54
    DeltaCd34 <- (kEddy / SEAD3DEP) * (Cd3L/SEAD3DEP - Cd4L/SEAD4DEP) / tScale  # Eq.55

    # NPP (Eq.46)
    vCa <- CaL / Ca0pre
    NPP <- (NPP0pre / tScale) *
      (1 + betaC1 * safe_log(vCa)) *
      (1 - betaC2 * pmax(0, vCa / betaC3 - 1)) *
      (1 - betaT1 * TmL)

    # Estoques de carbono (Eqs.56-63)
    Ca[i]  <- CaL  + EmCa_step - NPP + DeltaCba + DeltaCsa - DeltaCam     # Eq.56
    Cb[i]  <- CbL  + NPP - DeltaCba - DeltaCbs                            # Eq.57
    Cs[i]  <- CsL  + DeltaCbs - DeltaCsa                                  # Eq.58
    Cm[i]  <- CmL  + DeltaCam - DeltaCmd                                  # Eq.59
    Cd1[i] <- Cd1L + DeltaCmd  - DeltaCd12                                # Eq.60
    Cd2[i] <- Cd2L + DeltaCd12 - DeltaCd23                                # Eq.61
    Cd3[i] <- Cd3L + DeltaCd23 - DeltaCd34                                # Eq.62
    Cd4[i] <- Cd4L + DeltaCd34                                            # Eq.63

    # Forcing e temperatura (Eqs.64-71)
    Fco2 <- gammaA * safe_log(pmax(Ca[i], 1e-12) / Ca0pre)   # Eq.64
    FC   <- TmL * gammaA * log(2) / alphaA                    # Eq.70

    DeltaHmd  <- (TmL              - Hd1L / (SEAD1HCAP * tScale)) * hTr
    DeltaHd12 <- (Hd1L / (SEAD1HCAP * tScale) - Hd2L / (SEAD2HCAP * tScale)) * hTr
    DeltaHd23 <- (Hd2L / (SEAD2HCAP * tScale) - Hd3L / (SEAD3HCAP * tScale)) * hTr
    DeltaHd34 <- (Hd3L / (SEAD3HCAP * tScale) - Hd4L / (SEAD4HCAP * tScale)) * hTr

    Hm[i]  <- HmL  + Fco2 - FC - DeltaHmd              # Eq.65
    Hd1[i] <- Hd1L + DeltaHmd  - DeltaHd12              # Eq.66
    Hd2[i] <- Hd2L + DeltaHd12 - DeltaHd23              # Eq.67
    Hd3[i] <- Hd3L + DeltaHd23 - DeltaHd34              # Eq.68
    Hd4[i] <- Hd4L + DeltaHd34                           # Eq.69

    Tm[i]  <- Hm[i]  / (SURFHCAP  * tScale)              # Eq.71
    Td1[i] <- Hd1[i] / (SEAD1HCAP * tScale)
    Td2[i] <- Hd2[i] / (SEAD2HCAP * tScale)
    Td3[i] <- Hd3[i] / (SEAD3HCAP * tScale)
    Td4[i] <- Hd4[i] / (SEAD4HCAP * tScale)

    M_co2[i] <- Ca[i] / PPMCO2GTC
    F_rad[i] <- Fco2
    T_atm[i] <- Tm[i]

    # Danos fisicos estocasticos (Eqs.72-74) — parametros via cenario
    D_phys[i]     <- scn_d0 + scn_d1_dam * (Tm[i] - Tm[i-1]) + eps_damage[i]  # Eq.72
    Omega_clim[i] <- 1 / (1 + pmax(D_phys[i], 0))                             # Eq.73
    B_carb[i]     <- B_carb[i-1] - N_world[i]                             # Eq.74

    # =======================================================================
    # [C] POLITICA DE EMISSOES ESTOCASTICA (Eqs.37-39, NEW)
    # =======================================================================
    tau_m_eff      <- pol[i] * scenario$tau_m_pol                          # Eq.38a
    tau_var_eff    <- pol[i] * scenario$tau_var_pol                         # Eq.38b
    tau_pol_vec[i] <- tau_m_eff + tau_var_eff * (D_phys[i] - D_phys[i-1]) + eps_policy[i]  # Eq.38
    tau2_eff       <- tau2 * scenario$tau2_factor

    # Taxa de crescimento das emissoes domesticas (Eq.37)
    gn[i] <- tau1 * ye[i-1] - tau2_eff * rdg[i-1] - tau_pol_vec[i]   # GE1 Eq.27: tau1*y^e (sem (1-theta))

    # Emissoes domesticas (nivel)
    N_dev[i]     <- pmax(1e-12, N_dev[i-1] * exp(gn[i]))                  # Eq.42
    share_dev[i] <- N_dev[i] / N_world[i]

    # =======================================================================
    # [D] COMPONENTE ECONOMICO: bloco macro
    # =======================================================================

    # [D1] I&D verde e fluxos de capitais (Eqs.12, 15, 18)
    port[i] <- alpha1 * (gi[i-1] - gi_star[i-1] - embi[i-1])          # Eq.15
    # Eq.8: R&D induzido por demanda/IED, ANCORADO a intensidade R&D/PIB estavel [R2.3]
    # s = R&D/PIB relativo a base; termo -phi_rd*ln(s) puxa rdg->ye no longo prazo (nao-explosivo)
    rd_drv  <- ydt[i-1]                                                       # GE1 Eq.8: driver y^d
    s_rd    <- RD_lvl[i-1] / pmax(Yt[i-1] / Yt[1], 1e-9)                      # intensidade R&D/PIB (so p/ diagnostico; phi_rd=0 no GE1)
    rdg[i]  <- beta0 * rd_drv + (1 - exp(-beta1 * rdg[i-1])) * fdi[i-1] -
               phi_rd * log(pmax(s_rd, 1e-9))                                 # GE1: phi_rd=0 => sem ancora
    RD_lvl[i] <- RD_lvl[i-1] * (1 + rdg[i])
    fdi[i]  <- alpha2 * ydt[i-1] + alpha3 * rdg[i-1] - alpha4 * embi[i-1]  # GE1 Eq.12.1: driver y^d

    # Guards: limitar taxas de crescimento de fluxos financeiros
    port[i] <- pmax(pmin(port[i], 1.0), -0.9)
    fdi[i]  <- pmax(pmin(fdi[i],  1.0), -0.9)

    # [D2] EMBI e canal climatico (Eqs.24-25)
    embi_core <- phi0 + phi1 * osin[i-1] - phi2 * (epsilon[i-1] - pi_v[i-1]) + phi3 * gn[i-1]  # Eq.24
    embi[i]   <- embi_core + scn_phi4 * D_phys[i-1]                    # Eq.25
    embi[i]   <- pmax(pmin(embi[i], 0.5), -0.1)  # guard: EMBI em faixa economica razoavel

    # [D3] Juros domestico via paridade coberta (Eq.36)
    it[i]  <- (1 + mu3) * (it_star[i] + embi[i])
    gi[i]  <- (it[i] - it[i-1]) / pmax(abs(it[i-1]), 1e-12)
    gi[i]  <- pmax(pmin(gi[i], 2.0), -0.9)  # guard: taxa de juros nao muda +200%/-90% por periodo

    # [D4] Precos domesticos e cambio real (Eqs.26, 30)
    pdt[i] <- pd_bar + lambda4 * gi_star[i-1] + lambda5 * et[i-1]      # Eq.26
    Er[i]  <- (1 + et[i-1] + pft_vec[i-1] - pdt[i-1]) * Er[i-1]       # Eq.30

    # [D5] Composicao setorial logistica (Eqs.9-10)
    drv <- rdg[i-1] * Er[i]   # GE1 Eqs.4-5: logistico COM E_t^r (E^r nao removido no GE1)
    vi[i]    <- vi_max    / (1 + vi1    * exp(-vi2    * drv))
    theta[i] <- theta_max / (1 + theta1 * exp(-theta2 * drv))

    # [D6] Cambio nominal (Eqs.28-29)
    # GE1 Eq.21: ex_t = lambda1*(y^d_{-1} - y^bp_{-1}) — cambio reage ao diferencial de crescimento (lambda1<0)
    et[i] <- lambda1 * (ydt[i-1] - ybt[i-1])
    Ex[i] <- (1 + et[i-1]) * Ex[i-1]                                   # Eq.29

    # [D7] Elasticidades compostas (Eqs.7-8)
    epsilon[i] <- theta[i]   * eps_G + (1 - theta[i])  * eps_T         # Eq.7
    pi_v[i]    <- (1 - vi[i])* pi_G  + vi[i]           * pi_T          # Eq.8

    # [D8] Exportacoes reais (Eqs.1-2)
    z_i   <- z_ext_path[i]
    xt[i] <- eta * (pdt[i] - pft_vec[i] - et[i]) + epsilon[i] * z_i   # Eq.1
    E[i]  <- (1 + xt[i]) * E[i-1]                                      # Eq.2

    # [D9] Estoques financeiros (Eqs.16, 19)
    FDI[i]  <- (1 + fdi[i])  * FDI[i-1]                                # Eq.19
    PORT[i] <- (1 + port[i]) * PORT[i-1]                               # Eq.16

    # [D10] Divida com rollover (Eqs.20-21, NEW)
    if (NEW_MODEL) {
      # Ancora divida/PIB a nivel base (reacao de solvencia externa/fiscal) -> nao-explosivo [R2.3/R1.3]
      s_ext <- (ExDebtRes[i-1] / pmax(Yt[i-1], 1e-9)) / (ExDebtRes[1] / pmax(Yt[1], 1e-9))
      s_int <- (InDebt[i-1]    / pmax(Yt[i-1], 1e-9)) / (InDebt[1]    / pmax(Yt[1], 1e-9))
      ExDebtRes[i] <- (1 + (1 - omega) * ydt[i-1] + mu1 * it_star[i-1] - phi_debt * log(pmax(s_ext, 1e-9))) * ExDebtRes[i-1]   # Eq.17.3 + ancora
      InDebt[i]    <- (1 + theta_D * ydt[i-1] + mu2 * it[i-1] - phi_debt * log(pmax(s_int, 1e-9))) * InDebt[i-1]                # Eq.17.5 + ancora
    } else {
      ExDebtRes[i] <- (1 + mu1 * it_star[i-1]) * ExDebtRes[i-1] + (1 - sigma_debt) * PORT[i-1]   # old
      InDebt[i]    <- (1 + mu2 * it[i-1]) * InDebt[i-1] + sigma_debt * PORT[i-1]                  # old
    }

    # Clamp divida para evitar explosao numerica (max 50x PIB)
    debt_ceil <- 50 * abs(Yt[i-1])
    ExDebtRes[i] <- pmin(ExDebtRes[i], debt_ceil)
    InDebt[i]    <- pmin(InDebt[i],    debt_ceil)

    # [D11] Entradas de capitais e recursos externos (Eqs.3-4)
    C_cap[i] <- FDI[i] + PORT[i]                                          # Eq.3
    R[i]     <- E[i] + C_cap[i]                                           # Eq.4

    # Taxa de crescimento composta de capitais (Eq.5)
    if (is.finite(C_cap[i]) && is.finite(C_cap[i-1]) && abs(C_cap[i-1]) > 1e-12) {
      ct_rate[i] <- (C_cap[i] - C_cap[i-1]) / C_cap[i-1]
    } else {
      ct_rate[i] <- 0
    }

    # [D12] OSIN e sua variacao (Eqs.22-23)
    if (NEW_MODEL) {
      OSIN[i] <- pmin(ExDebtRes[i-1] * Ex[i-1] / pmax(abs(Kd[i-1]), 1e-12), 1)   # Eq.17.1 piecewise /Kd [GE.1]
    } else {
      gdp_fx  <- Yt[i-1] / pmax(abs(Ex[i-1]), 1e-12)
      OSIN[i] <- pmin(ExDebtRes[i-1] / pmax(abs(gdp_fx), 1e-12), 20)               # old /renda, clamp 20
    }
    if (is.finite(OSIN[i]) && is.finite(OSIN[i-1]) && abs(OSIN[i-1]) > 1e-12) {
      osin[i] <- (OSIN[i] - OSIN[i-1]) / OSIN[i-1]
    } else {
      osin[i] <- 0
    }                                                                    # Eq.23

    # [D13] Thirlwall-Hussain estendido (Eq.6)
    R_safe <- if (is.finite(R[i]) && abs(R[i]) > 1e-12) R[i] else 1e-12
    ybt[i] <- (
      ((E[i] / R_safe) * eta + psi + 1) * (pdt[i] - et[i] - pft_vec[i]) +
        (E[i] / R_safe) * epsilon[i] * z_i +
        (C_cap[i] / R_safe) * (ct_rate[i] - pdt[i])
    ) / pi_v[i]                                                         # Eq.6

    # [D14] Demanda domestica com canal clima (Eqs.31-32)
    profit_term <- rho * Yt[i-1] / K[i-1]
    yd_raw <- beta2 + beta3 * (                                            # Eq.31
      profit_term - it_star[i-1] * OSIN[i-1] - it[i-1] * (InDebt[i-1] / Yt[i-1])  # Eq.29 paper: OSIN + InDebt/Y
    )
    ydt[i] <- Omega_clim[i-1] * yd_raw                                    # Eq.32

    # [D15] Crescimento efetivo (Eq.33)
    ye[i] <- min(ybt[i], ydt[i])   # Eq.9 (REVERT Path B): fechamento por min(y^bp, y^d)

    # Clamp ANTES de atualizar Y e K (evita explosao numerica em MC)
    ye[i]  <- pmax(pmin(ye[i], 0.5), -0.5)
    ybt[i] <- pmax(pmin(ybt[i], 0.5), -0.5)
    ydt[i] <- pmax(pmin(ydt[i], 0.5), -0.5)

    # [D16] Produto e capital (Eqs.34-35, NEW: K cresce a ye, condicao kaldoriana)
    Yt[i] <- (1 + ye[i]) * Yt[i-1]                                     # Eq.34
    if (NEW_MODEL) {
      Kd[i]   <- (1 + ydt[i]) * Kd[i-1]
      Kfdi[i] <- (1 + fdi[i]) * Kfdi[i-1]
      K[i]    <- Kd[i] + Kfdi[i]                                       # Eq.35: K = Kd + Kfdi
    } else {
      K[i] <- (1 + ye[i]) * K[i-1]; Kd[i] <- K[i]; Kfdi[i] <- 0        # old (K unico)
    }

    # Razoes de acompanhamento
    KY_ratio[i]      <- K[i] / Yt[i]
    InDebtY_ratio[i] <- InDebt[i] / Yt[i]
    EY_ratio[i]      <- E[i] / Yt[i]

    # Guard contra NaN propagado — reset completo se detectado
    if (!is.finite(Yt[i]) || !is.finite(K[i]) || !is.finite(embi[i]) ||
        !is.finite(ExDebtRes[i]) || !is.finite(InDebt[i])) {
      Yt[i] <- Yt[i-1]; K[i] <- K[i-1]; Kd[i] <- Kd[i-1]; Kfdi[i] <- Kfdi[i-1]
      ye[i] <- 0; ybt[i] <- 0; ydt[i] <- 0
      embi[i] <- embi[i-1]; it[i] <- it[i-1]; gi[i] <- 0
      ExDebtRes[i] <- ExDebtRes[i-1]; InDebt[i] <- InDebt[i-1]
      E[i] <- E[i-1]; Ex[i] <- Ex[i-1]; Er[i] <- Er[i-1]
      FDI[i] <- FDI[i-1]; PORT[i] <- PORT[i-1]
      C_cap[i] <- C_cap[i-1]; R[i] <- R[i-1]; OSIN[i] <- OSIN[i-1]
    }
  }

  # =========================================================================
  # Retorno: data.frame com todas as series
  # =========================================================================
  data.frame(
    scenario  = scenario$name,
    t         = seq_len(Tsim) - 1L,
    year      = start_year + (seq_len(Tsim) - 1L) / tScale_clim,
    # --- Macro ---
    ye = ye,  yd = ydt,  ybp = ybt,  xt = xt,
    eps = epsilon, pi = pi_v, theta = theta, vi = vi,
    R = R, E = E, C = C_cap, FDI = FDI, PORT = PORT,
    OSIN = OSIN, ExDebtRes = ExDebtRes, InDebt = InDebt,
    Y = Yt, K = K,
    i_dom = it, i_star = it_star,
    Er = Er, Ex = Ex,
    pdt = pdt, et = et, pft = pft_vec,
    ct = ct_rate, fdi = fdi, port = port, embi = embi,
    gi = gi, gi_star = gi_star, gn = gn, rdg = rdg, osin = osin,
    ky_ratio = KY_ratio, indebty_ratio = InDebtY_ratio, ey_ratio = EY_ratio,
    tau_pol = tau_pol_vec,
    # --- Emissoes ---
    N_world = N_world, N_dev = N_dev, share_dev = share_dev,
    z_ext = z_ext_path, g_world = g_world,
    # --- Clima ---
    M_co2 = M_co2, F_rad = F_rad, T_atm = T_atm,
    D_phys = D_phys, Omega_clim = Omega_clim, B_carb = B_carb,
    Ca = Ca, Cm = Cm, Cb = Cb, Cs = Cs,
    Cd1 = Cd1, Cd2 = Cd2, Cd3 = Cd3, Cd4 = Cd4,
    Tm_layer = Tm, Td1 = Td1, Td2 = Td2, Td3 = Td3, Td4 = Td4,
    F_co2 = F_rad,
    # --- Estocastico ---
    eps_damage = eps_damage, eps_policy = eps_policy,
    chi_z = chi_z_draw
  )
}
