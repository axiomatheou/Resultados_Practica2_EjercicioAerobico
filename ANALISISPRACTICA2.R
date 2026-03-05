# ============================================================
#   Análisis estadístico - Práctica 2
#   Santiago Caballero Rosas
#   Ejercicio aeróbico corto e intenso
#   n = 6 sujetos, medidas repetidas en 6 tiempos
#
#   Tiempos: -1 = reposo basal
#             0 = post-ejercicio inmediato
#             5, 10, 15, 20 = recuperación (min)
#
#   Variables: Temp (°C), Ps (mmHg), Pd (mmHg), O2 (%), FC (BPM)
# ============================================================


# --- paquetes -

library(tidyverse)
library(rstatix)


# ============================================================
# 1.  DATOS
# ============================================================

df <- tibble(
  ID        = rep(c("VI.M","V2.M","V3.M","VI.F","V2.F","V3.F"), each = 6),
  Sexo      = rep(c("Masculino","Masculino","Masculino",
                    "Femenino","Femenino","Femenino"), each = 6),
  Fuma      = rep(c("Si","No","No","No","No","Si"), each = 6),
  Ejercicio = rep(c("No","No","Si","No","Si","Si"), each = 6),
  Tipo_ej   = rep(c(NA, NA, "Hipertrofico", NA, "Aerobico", "Hipertrofico"), each = 6),
  Tiempo    = rep(c(-1L, 0L, 5L, 10L, 15L, 20L), times = 6),
  Temp      = c(36.6, 37.0, 37.0, 37.0, 36.6, 36.5,
                35.9, 36.6, 36.5, 36.6, 36.6, 36.6,
                36.6, 36.6, 36.6, 35.9, 35.8, 35.8,
                37.0, 36.6, 36.6, 36.6, 36.6, 36.6,
                37.0, 36.4, 36.5, 36.6, 36.6, 36.1,
                36.6, 36.6, 36.4, 36.5, 36.5, 36.6),
  Ps        = c(134L, 150L, 141L, 131L, 155L, 153L,
                145L, 161L, 155L, 148L, 127L, 123L,
                120L, 153L, 124L, 148L, 104L, 107L,
                115L, 134L, 116L,  97L, 111L, 120L,
                112L, 150L, 115L, 108L, 103L, 136L,
                143L, 152L, 144L, 138L, 121L, 128L),
  Pd        = c( 91L,  78L,  78L,  78L,  89L,  91L,
                 90L,  98L, 100L,  96L,  86L,  87L,
                 75L,  80L,  71L,  68L,  56L,  65L,
                 82L,  81L,  79L,  67L,  85L,  86L,
                 82L,  65L,  65L,  64L,  89L,  92L,
                 102L, 101L,  84L,  85L,  89L,  83L),
  O2        = c( 96L,  90L,  90L,  92L,  95L,  95L,
                 95L,  81L,  91L,  93L,  91L,  94L,
                 93L,  92L,  93L,  89L,  92L,  92L,
                 96L,  83L,  93L,  91L,  93L,  97L,
                 95L,  95L,  94L,  94L,  97L,  92L,
                 95L,  92L,  95L,  96L,  95L,  96L),
  FC        = c( 84L, 152L, 150L, 126L, 127L, 128L,
                 92L, 146L, 119L, 122L, 107L, 139L,
                 91L, 119L,  97L, 104L, 100L, 105L,
                 73L, 176L,  94L,  95L, 106L, 106L,
                 83L, 125L,  98L, 103L, 102L, 105L,
                 81L, 114L, 104L,  92L,  93L,  94L)
)

df <- dplyr::mutate(df,
                    ID        = factor(ID),
                    Sexo      = factor(Sexo),
                    Fuma      = factor(Fuma,      levels = c("No","Si")),
                    Ejercicio = factor(Ejercicio, levels = c("No","Si")),
                    Tipo_ej   = factor(Tipo_ej),
                    Tiempo_f  = factor(Tiempo, levels = c(-1, 0, 5, 10, 15, 20))
)


# ============================================================
# 2.  DELTAS  (ΔX = X(t) – X_reposo)
# ============================================================

df <- dplyr::ungroup(
  dplyr::mutate(
    dplyr::group_by(df, ID),
    dTemp = Temp - Temp[Tiempo == -1],
    dPs   = Ps   - Ps[Tiempo   == -1],
    dPd   = Pd   - Pd[Tiempo   == -1],
    dO2   = O2   - O2[Tiempo   == -1],
    dFC   = FC   - FC[Tiempo   == -1]
  )
)

vars_orig  <- c("Temp","Ps","Pd","O2","FC")
vars_delta <- c("dTemp","dPs","dPd","dO2","dFC")


# ============================================================
# 3.  DESCRIPTIVA
# ============================================================

desc_general <- dplyr::summarise(
  dplyr::group_by(df, Tiempo),
  across(all_of(vars_orig),
         list(media = ~round(mean(.), 2),
              DE    = ~round(sd(.), 2),
              med   = ~round(median(.), 2),
              min   = ~min(.),
              max   = ~max(.)),
         .names = "{.col}_{.fn}"),
  .groups = "drop"
)

desc_sexo <- dplyr::summarise(
  dplyr::group_by(df, Sexo, Tiempo),
  across(all_of(vars_orig),
         list(media = ~round(mean(.), 2),
              DE    = ~round(sd(.), 2)),
         .names = "{.col}_{.fn}"),
  .groups = "drop"
)

desc_deltas <- dplyr::summarise(
  dplyr::group_by(
    dplyr::filter(df, Tiempo != -1),
    Tiempo),
  across(all_of(vars_delta),
         list(media = ~round(mean(.), 2),
              DE    = ~round(sd(.), 2)),
         .names = "{.col}_{.fn}"),
  .groups = "drop"
)


# ============================================================
# 4.  SHAPIRO-WILK
# ============================================================

sw_res <- dplyr::summarise(
  dplyr::group_by(df, Tiempo),
  across(all_of(vars_orig),
         list(W = ~shapiro.test(.)$statistic,
              p = ~shapiro.test(.)$p.value),
         .names = "{.col}_{.fn}"),
  .groups = "drop"
)

sw_tabla <- dplyr::bind_rows(lapply(vars_orig, function(v) {
  tmp <- dplyr::select(sw_res, Tiempo,
                       W = paste0(v, "_W"),
                       p = paste0(v, "_p"))
  dplyr::mutate(tmp,
                Variable = v,
                W        = round(W, 4),
                p        = round(p, 4),
                Normal   = ifelse(p > 0.05, "Si", "No*")
  )[, c("Variable","Tiempo","W","p","Normal")]
}))


# ============================================================
# 5.  FRIEDMAN
# ============================================================

friedman_res <- dplyr::bind_rows(lapply(vars_orig, function(v) {
  tmp <- dplyr::select(df, ID, Tiempo_f, value = all_of(v))
  res <- rstatix::friedman_test(data = tmp, formula = value ~ Tiempo_f | ID)
  tibble(
    Variable = v,
    chi2     = round(res$statistic, 3),
    df       = res$df,
    p        = round(res$p, 4),
    sig      = ifelse(res$p < 0.001, "***",
                      ifelse(res$p < 0.01, "**",
                             ifelse(res$p < 0.05, "*", "ns")))
  )
}))


# ============================================================
# 6.  POST-HOC DUNN + HOLM
# ============================================================

dunn_res <- dplyr::bind_rows(lapply(vars_orig, function(v) {
  tmp <- dplyr::select(df, ID, Tiempo_f, value = all_of(v))
  ph  <- rstatix::dunn_test(data = tmp,
                            formula = value ~ Tiempo_f,
                            p.adjust.method = "holm")
  dplyr::mutate(
    dplyr::select(ph, group1, group2, statistic, p, p.adj, p.adj.signif),
    Variable = v, .before = 1
  )
}))


# ============================================================
# 7.  WILCOXON PAREADO: reposo (t=-1) vs post-ejercicio (t=0)
# ============================================================

wilcox_reposo_post <- dplyr::bind_rows(lapply(vars_orig, function(v) {
  x <- dplyr::pull(dplyr::arrange(dplyr::filter(df, Tiempo == -1), ID), all_of(v))
  y <- dplyr::pull(dplyr::arrange(dplyr::filter(df, Tiempo ==  0), ID), all_of(v))
  res <- stats::wilcox.test(x, y,
                            paired      = TRUE,
                            exact       = TRUE,
                            alternative = "two.sided",
                            conf.int    = TRUE,
                            conf.level  = 0.95)
  tibble(
    Variable = v,
    V        = res$statistic,
    p        = round(res$p.value, 4),
    sig      = ifelse(res$p.value < 0.001, "***",
                      ifelse(res$p.value < 0.01, "**",
                             ifelse(res$p.value < 0.05, "*", "ns"))),
    IC_inf   = round(res$conf.int[1], 2),
    IC_sup   = round(res$conf.int[2], 2)
  )
}))


# ============================================================
# 8.  RECUPERACIÓN: t=0 vs t=5,10,15,20  (Wilcoxon + Bonferroni)
# ============================================================

tiempos_rec <- c(5L, 10L, 15L, 20L)
m_bon       <- length(tiempos_rec)

wilcox_rec <- dplyr::bind_rows(lapply(vars_orig, function(v) {
  base <- dplyr::pull(dplyr::arrange(dplyr::filter(df, Tiempo == 0), ID), all_of(v))
  dplyr::bind_rows(lapply(tiempos_rec, function(t) {
    comp <- dplyr::pull(dplyr::arrange(dplyr::filter(df, Tiempo == t), ID), all_of(v))
    res  <- tryCatch(
      stats::wilcox.test(base, comp, paired = TRUE, exact = TRUE,
                         alternative = "two.sided"),
      warning = function(w) suppressWarnings(
        stats::wilcox.test(base, comp, paired = TRUE, exact = FALSE,
                           correct = TRUE, alternative = "two.sided"))
    )
    p_adj <- min(res$p.value * m_bon, 1)
    tibble(
      Variable = v,
      t_comp   = t,
      V        = res$statistic,
      p        = round(res$p.value, 4),
      p_adj    = round(p_adj, 4),
      sig      = ifelse(p_adj < 0.001, "***",
                        ifelse(p_adj < 0.01, "**",
                               ifelse(p_adj < 0.05, "*", "ns")))
    )
  }))
}))


# ============================================================
# 9.  MANN-WHITNEY POR SEXO
# ============================================================

mw_sexo <- dplyr::bind_rows(lapply(vars_orig, function(v) {
  dplyr::bind_rows(lapply(c(-1L, 0L, 5L, 10L, 15L, 20L), function(t) {
    masc <- dplyr::pull(dplyr::filter(df, Tiempo == t, Sexo == "Masculino"), all_of(v))
    fem  <- dplyr::pull(dplyr::filter(df, Tiempo == t, Sexo == "Femenino"),  all_of(v))
    res  <- stats::wilcox.test(masc, fem, paired = FALSE,
                               exact = TRUE, alternative = "two.sided")
    tibble(
      Variable = v,
      Tiempo   = t,
      U        = res$statistic,
      p        = round(res$p.value, 4),
      sig      = ifelse(res$p.value < 0.05, "*", "ns")
    )
  }))
}))


# ============================================================
# 10. CORRELACIONES DE SPEARMAN
# ============================================================

cor_todos <- cor(df[, vars_orig], method = "spearman", use = "complete.obs")

cor_t0 <- cor(
  dplyr::select(dplyr::filter(df, Tiempo == 0), all_of(vars_orig)),
  method = "spearman", use = "complete.obs"
)

cor_pval <- outer(vars_orig, vars_orig, FUN = Vectorize(function(a, b) {
  stats::cor.test(df[[a]], df[[b]], method = "spearman", exact = FALSE)$p.value
}))
rownames(cor_pval) <- vars_orig
colnames(cor_pval) <- vars_orig


# ============================================================
# 11. MAGNITUD DEL EFECTO  (r de Wilcoxon, reposo vs t=0)
# ============================================================

N_obs <- 12L

efecto <- dplyr::bind_rows(lapply(vars_orig, function(v) {
  x <- dplyr::pull(dplyr::arrange(dplyr::filter(df, Tiempo == -1), ID), all_of(v))
  y <- dplyr::pull(dplyr::arrange(dplyr::filter(df, Tiempo ==  0), ID), all_of(v))
  res <- suppressWarnings(
    stats::wilcox.test(x, y, paired = TRUE, exact = FALSE,
                       correct = TRUE, alternative = "two.sided")
  )
  Z    <- qnorm(res$p.value / 2)
  r_ef <- abs(Z) / sqrt(N_obs)
  tibble(
    Variable = v,
    Z        = round(Z, 3),
    r        = round(r_ef, 3),
    magnitud = ifelse(r_ef >= 0.5, "grande",
                      ifelse(r_ef >= 0.3, "mediano",
                             ifelse(r_ef >= 0.1, "pequeno", "trivial")))
  )
}))


# ============================================================
# RESULTADOS
# ============================================================

cat("\n=== 3. DESCRIPTIVA GENERAL POR TIEMPO ===\n")
print(as.data.frame(desc_general))

cat("\n=== 3b. DESCRIPTIVA POR SEXO Y TIEMPO ===\n")
print(as.data.frame(desc_sexo))

cat("\n=== 3c. DESCRIPTIVA DE DELTAS (excluye reposo) ===\n")
print(as.data.frame(desc_deltas))

cat("\n=== 4. SHAPIRO-WILK ===\n")
print(as.data.frame(sw_tabla))

cat("\n=== 5. FRIEDMAN ===\n")
print(as.data.frame(friedman_res))

cat("\n=== 6. POST-HOC DUNN + HOLM ===\n")
print(as.data.frame(dunn_res))

cat("\n=== 7. WILCOXON PAREADO: reposo vs post-ejercicio ===\n")
print(as.data.frame(wilcox_reposo_post))

cat("\n=== 8. RECUPERACION: t=0 vs t=5,10,15,20 (Bonferroni) ===\n")
print(as.data.frame(wilcox_rec))

cat("\n=== 9. MANN-WHITNEY POR SEXO ===\n")
print(as.data.frame(mw_sexo))

cat("\n=== 10. CORRELACIONES SPEARMAN (todos los tiempos) ===\n")
print(round(cor_todos, 3))

cat("\n=== 10b. CORRELACIONES SPEARMAN (solo t=0) ===\n")
print(round(cor_t0, 3))

cat("\n=== 10c. p-VALORES CORRELACIONES ===\n")
print(round(cor_pval, 4))

cat("\n=== 11. MAGNITUD DEL EFECTO (r de Wilcoxon) ===\n")
print(as.data.frame(efecto))

cat("\n--- Fin del analisis ---\n")