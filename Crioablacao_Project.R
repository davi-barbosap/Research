# ==============================================================================
# SINGLE-PROPORTION META-ANALYSIS — Crioablacao de Mama  (v3.5)
# Modelo: GLMM (logistico de intercepto aleatorio) + PLOGIT
# ------------------------------------------------------------------------------
# Historico:
#   v1  script original (auto-deteccao de subgrupos/covariaveis).
#   v2  allowlists, validacao event<=n, rename meta->fit, LOO GLMM manual.
#   v3  (ESTA)  ajustes 1-9 discutidos, verificados empiricamente nos 10 estudos:
#     1. Allowlist de subgrupos corrigida p/ bater com a planilha (subgroup1) e
#        reduzida a UM contraste confirmatorio; covariaveis separadas em
#        CONFIRMATORIA (luminal_prop) vs EXPLORATORIAS (as demais).
#     2. Meta-regressao PRIMARIA = rma.glmm (metareg, SEM correcao de
#        continuidade). Permutacao roda SO num ramo de sensibilidade em
#        rma.uni-logit (escalc PLO), pois permutest nao tem metodo p/ rma.glmm;
#        a correcao de continuidade nos 3 zeros incide APENAS nesse ramo.
#     3. Multiplicidade: Holm sobre os p de permutacao de todos os moderadores.
#     4. R^2 removido do log/resumo (instavel em rma.glmm com k pequeno).
#     5. Trim-and-fill removido (reajusta por inverse-variance, nao pelo GLMM);
#        mantidos funnel + Peters + log de estudos efetivamente usados.
#     6. tau.common = TRUE nos ajustes com subgrupo (niveis de k=4-6).
#     7. Sensibilidade IV+logit+HKSJ do efeito combinado.
#     8. tau^2 e intervalo de predicao (PI) adicionados ao resumo. I^2
#        reportado como grandeza descritiva (nos dados atuais ~38%, moderado).
#     9. Reprodutibilidade: leitura opcional de CSV congelado, set.seed global,
#        sessionInfo() gravado ao final.
#   v3.1 HOTFIX: (a) Peters usava peters$k (inexistente) -> NULL -> if() estourava
#        fora de tryCatch e abortava o desfecho; trocado por peters$df + 2L e
#        guarda isTRUE(). (b) Holm passa a corrigir SO as exploratorias; a
#        confirmatoria (luminal_prop) fica sem ajuste. (c) ramo de permutacao
#        documentado como REML/IV-logit (a primaria e ML/rma.glmm).
#   v3.2: (a) allowlist de subgrupos alinhada aos cabecalhos REAIS das 3
#        abas: subgroup1 (definicao de recorrencia, CONFIRMATORIO), subgroup2
#        (selecao de pacientes, EXPLORATORIO) e subgroup (modo de confirmacao da
#        ablacao, EXPLORATORIO). Na v3.1 so 'subgroup1' existia na allowlist, por
#        isso selecao e ascertainment nao rodaram. (b) Papel de cada subgrupo vai
#        para o log e para a tabela de subgrupos (antes tudo saia "EXPLORATORIO").
#        (c) Nova saida <desfecho>_Subgroups.csv (k, prevalencia, IC, I2 por nivel
#        + Q/p entre grupos) para a tabela suplementar de subgrupos. (d) Meta-
#        regressao passa a gravar beta, SE e z (alem dos p) no _MetaReg_pvalues.csv,
#        para a tabela suplementar de meta-regressao. (e) Abas de sensibilidade
#        (CONFIG$sensitivity_sheets) rodam so modelo principal + HKSJ + forest +
#        LOO; funnel/Peters/meta-regressao nao se aplicam a elas. (f) Nomes de
#        arquivo de subgrupo legiveis (Subgroup_RecurrenceDefinition etc.).
#   v3.3: (a) Saida em /Users/davibarbosa/Desktop/Crio. (b) Snapshot
#        automatico dos dados lidos (data_snapshot/<aba>.csv + data/hora) e
#        congelamento MULTI-ABA: se CONFIG$frozen_dir tiver os CSVs, eles sao a
#        fonte (na v3.2 o csv_frozen so aceitava 1 aba e quebrava as demais).
#        (c) set.seed() antes de CADA permutacao: o p de permutacao nao depende
#        mais da ordem/numero de covariaveis e desfechos. (d) HKSJ com ajuste
#        ad hoc (adhoc.hakn.ci = "IQWiG6"): o IC HKSJ nunca fica mais estreito que
#        o IC classico (relevante com k pequeno e baixa heterogeneidade).
#        (e) Aviso no log quando um nivel de subgrupo tem k < min_k_level (3):
#        estimativa instavel; reportar como tal. (f) Rotulo "Proportion" em vez de
#        "Prevalence" (IBTR e sucesso da ablacao sao proporcoes cumulativas, nao
#        prevalencias). (g) Log da cobertura de cada covariavel (k_cov/k e
#        estudos sem dado), p/ declarar no texto (ex.: Graña-Lopez sem rt/endo).
#        (h) Dados de 28/11/2026: Goldaracena 2026 substitui 2023; Jean 56/60,
#        Cazzato 21/22, Huang 27/27 em Ablation Success; endo Cazzato = 0,48
#        (minimo documentado); Vogl 2024 excluido no texto completo.
#   v3.4: saidas organizadas por desfecho. Estrutura em CONFIG$out_dir:
#        resumo_desfechos.csv e log_meta.txt na raiz;
#        _Execucao/ (data_snapshot/ + sessionInfo.txt);
#        uma pasta por desfecho (ex.: IBTR_Recurrence/) com Figuras/ (PNG+TIFF),
#        Tabelas/ (CSV) e Relatorios/ (DOCX). Os nomes de arquivo mantem o
#        nome do desfecho no inicio, para nao haver ambiguidade se forem copiados.
#   v3.5 (ESTA): figuras prontas p/ publicacao. (a) Forest principal: o
#        argumento ref (em %) inflava o eixo ate 400; removido e xlim calculado
#        pelos ICs e pelo PI (multiplos de 5, entre 0 e 100). (b) Rotulos
#        "Proportion (%)", 1 casa decimal, quadrados menores. (c) Mesmo eixo
#        e rotulos nos forests de subgrupo. (d) Leave-one-out limpo: sem linhas
#        de PI por estudo, sem colunas tau2/tau e sem bloco de detalhes.
#        (e) Altura da figura proporcional ao numero de linhas (menos branco).
#        (f) Bubble: rotulos de estudos com mesmas coordenadas nao se sobrepoem
#        (ex.: Fine e Holmes, ambos 3,6%).
#   NOTA DE MANUSCRITO: com Goldaracena 2026, Huang e Ye em "True Recurrence" com
#   criterios expandidos, a sobreposicao entre definicao de recorrencia e selecao
#   de pacientes DIMINUIU, mas luminal_prop e follow_up_mo seguem correlacionados
#   com subgroup1. O efeito NAO e atribuivel ao subtipo luminal isoladamente.
#   Estrato "Mixed" (k=3) -> estimativa por nivel instavel; tau comum mitiga.
# Saidas graficas em PNG e TIFF a >= 300 dpi (pacote ragg).
# Referencias: Schwarzer 2019; Stijnen 2010; Munn/Barker (JBI) 2021.
# ==============================================================================

set.seed(2025)                                    # [v3-9] reprodutibilidade (v3.3: tambem por permutacao)

CONFIG <- list(
  gs_url  = "https://docs.google.com/spreadsheets/d/1hmYzg0fDSPuRdiZ76aiPiPXKy5SQ72cLUr8yRSgURHU/edit?gid=56324032#gid=56324032",
  public  = TRUE,
  # [v3-9] Se um CSV congelado for informado e existir, ELE e a fonte (a planilha
  # publica pode mudar silenciosamente entre execucoes). Deixe NULL p/ ler o GS.
  csv_frozen = NULL,                              # legado (1 aba); prefira frozen_dir
  # [v3.3-b] Pasta com um CSV por aba (<nome da aba>.csv). Se existir e tiver
  # CSVs, e a fonte. Para congelar: copie data_snapshot/ de uma execucao para
  # ca e aponte frozen_dir para ela.
  frozen_dir = NULL,                              # ex.: "/Users/davibarbosa/Desktop/Crio/dados_congelados"
  out_dir = "/Users/davibarbosa/Desktop/Crio",    # [v3.3-a]
  seed    = 2025,
  
  col_event = "event",
  col_n     = "n",
  col_study = "study",
  
  # ---- ALLOWLISTS EXPLICITAS -------------------------------------------------
  # [v3.2-a] Os nomes DEVEM bater com os cabecalhos reais de CADA aba:
  #   IBTR & Recurrence -> subgroup1 (recorrencia), subgroup2 (selecao)
  #   Ablation Success  -> subgroup  (modo de confirmacao)
  # select_subgroups() usa so as colunas presentes em cada aba.
  subgroups  = c("subgroup1", "subgroup2", "subgroup"),
  # [v3.2-b] Papel e rotulo de cada subgrupo (log, tabela e nome de arquivo).
  subgroup_roles  = c(subgroup1 = "confirmatory", subgroup2 = "exploratory",
                      subgroup  = "exploratory"),
  subgroup_labels = c(subgroup1 = "RecurrenceDefinition",
                      subgroup2 = "PatientSelection",
                      subgroup  = "Ascertainment"),
  # [v3.2-e] Abas de sensibilidade: so modelo principal, HKSJ, forest e LOO.
  sensitivity_sheets = c("IBTR Curative Sensitivity"),
  # Moderador continuo CONFIRMATORIO (prespecificado no PROSPERO).
  covariates_confirmatory = c("luminal_prop"),
  # Moderadores EXPLORATORIOS (reportar como geradores de hipotese).
  covariates_exploratory  = c("tumor_size_mm", "follow_up_mo",
                              "rt_prop", "endo_prop"),
  auto_detect = FALSE,   # fallback de auto-deteccao mantido desligado
  
  loo_manual = TRUE,
  
  min_k_bias    = 10,
  min_k_per_cov = 10,
  min_k_level   = 3,     # [v3.3-e] aviso p/ nivel de subgrupo com k abaixo disso
  max_sg_levels = 6,
  perm_iter     = 5000,  # [v3-2] iteracoes do teste de permutacao
  
  width = 3000, height = 2500, res = 300, formats = c("png", "tiff"),
  
  labels = c(
    tumor_size_mm = "Tumor size (mm)",
    luminal_prop  = "Proportion of luminal subtype",
    follow_up_mo  = "Follow-up (months)",
    rt_prop       = "Proportion receiving radiotherapy",
    endo_prop     = "Proportion receiving endocrine therapy"
  )
)

if (!require("pacman")) install.packages("pacman")
# [v3] metafor entra explicitamente (escalc / rma.uni / permutest).
pacman::p_load(googlesheets4, ragg, meta, metafor, officer)

if (isTRUE(CONFIG$public)) googlesheets4::gs4_deauth()

dir.create(CONFIG$out_dir, showWarnings = FALSE, recursive = TRUE)
log_file <- file.path(CONFIG$out_dir, "log_meta.txt")
logmsg <- function(...) {
  msg <- paste0(format(Sys.time(), "%H:%M:%S"), " | ", sprintf(...))
  cat(msg, "\n"); cat(msg, "\n", file = log_file, append = TRUE)
}
cat("", file = log_file)

save_plot <- function(path_noext, draw, height = CONFIG$height) {
  for (fmt in CONFIG$formats) {
    fn <- paste0(path_noext, ".", fmt)
    if (fmt == "png")
      ragg::agg_png(fn, width = CONFIG$width, height = height, res = CONFIG$res)
    else
      ragg::agg_tiff(fn, width = CONFIG$width, height = height,
                     res = CONFIG$res, compression = "lzw")
    draw(); invisible(dev.off())
  }
}

nice_label <- function(col) {
  if (!is.null(CONFIG$labels[[col]])) return(CONFIG$labels[[col]])
  tools::toTitleCase(gsub("_", " ", col))
}

pad_xlim <- function(x, left = 0.42, right = 0.15) {
  x <- x[is.finite(x)]
  r <- range(x, na.rm = TRUE); d <- diff(r); if (d == 0) d <- abs(r[1]) + 1
  c(r[1] - left * d, r[2] + right * d)
}

# [v3.5-a] Eixo do forest (em %) a partir dos ICs dos estudos e do PI
forest_xlim <- function(fit) {
  v <- plogis(c(fit$lower, fit$upper, fit$lower.predict, fit$upper.predict,
                fit$lower.random, fit$upper.random)) * 100
  v <- v[is.finite(v)]
  c(max(0, floor(min(v) / 5) * 5), min(100, ceiling(max(v) / 5) * 5))
}
# [v3.5-e] Altura proporcional ao numero de linhas do forest
fig_height <- function(n_rows) max(1100, 350 + 52 * n_rows)

# [v3-6] fit_metaprop aceita tau.common (TRUE quando ha subgrupo)
fit_metaprop <- function(df, subgroup = NULL, tau.common = FALSE) {
  args <- list(event = df$event, n = df$n, studlab = df$study, data = df,
               sm = "PLOGIT", method = "GLMM", method.tau = "ML",
               random = TRUE, common = FALSE, prediction = TRUE)
  if (!is.null(subgroup)) {
    args$subgroup <- subgroup; args$subgroup.name <- ""
    args$tau.common <- tau.common
  }
  do.call(metaprop, args)
}

# [v3-7] Efeito combinado por Inverse-Variance + logit + HKSJ (sensibilidade)
fit_metaprop_hksj <- function(df) {
  metaprop(event = df$event, n = df$n, studlab = df$study, data = df,
           sm = "PLOGIT", method = "Inverse", method.random.ci = "HK",
           adhoc.hakn.ci = "IQWiG6",                 # [v3.3-d]
           random = TRUE, common = FALSE, prediction = TRUE)
}

# ---- Seletores por allowlist -------------------------------------------------
select_subgroups <- function(df, allow) {
  cols <- intersect(allow, names(df))
  cols[vapply(cols, function(c) {
    v <- df[[c]]
    if (is.numeric(v)) return(FALSE)
    k <- length(unique(v[!is.na(v) & nzchar(as.character(v))]))
    k >= 2 && k <= CONFIG$max_sg_levels
  }, logical(1))]
}
select_covariates <- function(df, allow) {
  cols <- intersect(allow, names(df))
  cols[vapply(cols, function(c) is.numeric(df[[c]]) &&
                sum(!is.na(df[[c]])) >= 3, logical(1))]
}
detect_subgroups_auto <- function(df, core) {
  cand <- setdiff(names(df), core)
  cand <- cand[!is.na(cand) & nzchar(cand) & !grepl("^\\.\\.\\.", cand)]
  cand[vapply(cand, function(c) {
    v <- df[[c]]; if (is.numeric(v)) return(FALSE)
    k <- length(unique(v[!is.na(v) & nzchar(as.character(v))]))
    k >= 2 && k <= CONFIG$max_sg_levels
  }, logical(1))]
}
detect_covariates_auto <- function(df, core) {
  cand <- setdiff(names(df), core)
  cand <- cand[!is.na(cand) & nzchar(cand) & !grepl("^\\.\\.\\.", cand)]
  cand[vapply(cand, function(c) is.numeric(df[[c]]) &&
                sum(!is.na(df[[c]])) >= 3, logical(1))]
}
resolve_subgroups <- function(df, core) {
  sg <- select_subgroups(df, CONFIG$subgroups)
  if (length(sg) == 0 && isTRUE(CONFIG$auto_detect)) {
    sg <- detect_subgroups_auto(df, core)
    if (length(sg))
      logmsg("  [AVISO] allowlist de subgrupos vazia; auto-deteccao ATIVA: %s",
             paste(sg, collapse = ", "))
  }
  sg
}

# [v3-1] Covariaveis = confirmatoria + exploratorias, com rotulo de papel.
resolve_covariates <- function(df) {
  conf <- select_covariates(df, CONFIG$covariates_confirmatory)
  expl <- select_covariates(df, CONFIG$covariates_exploratory)
  if (length(conf) == 0 && length(expl) == 0 && isTRUE(CONFIG$auto_detect)) {
    auto <- detect_covariates_auto(df, c("event", "n", "study"))
    if (length(auto)) {
      logmsg("  [AVISO] allowlists de covariaveis vazias; auto-deteccao ATIVA: %s",
             paste(auto, collapse = ", "))
      expl <- auto
    }
  }
  data.frame(cov = c(conf, expl),
             role = c(rep("confirmatory", length(conf)),
                      rep("exploratory",  length(expl))),
             stringsAsFactors = FALSE)
}

# [v3-2] Permutacao no ramo IV-logit (rma.uni, REML). Retorna p de permutacao
# do coeficiente do moderador. Modelo DELIBERADAMENTE distinto da primaria
# (metareg/rma.glmm usa ML): a permutacao e IV-logit/REML e a correcao de
# continuidade (0.5) de escalc PLO incide nos estudos de celula-zero — declarar
# ambos (REML/IV-logit e a cc nos zeros) como caracteristicas DESTE ramo.
perm_pval_ivlogit <- function(df, cov) {
  esc <- metafor::escalc(measure = "PLO", xi = df$event, ni = df$n)
  ok  <- is.finite(esc$yi) & is.finite(esc$vi) & !is.na(df[[cov]])
  if (sum(ok) < CONFIG$min_k_per_cov) return(NA_real_)
  mr_uni <- tryCatch(
    metafor::rma.uni(yi = esc$yi[ok], vi = esc$vi[ok],
                     mods = ~ df[[cov]][ok], method = "REML"),
    error = function(e) NULL)
  if (is.null(mr_uni)) return(NA_real_)
  set.seed(CONFIG$seed)                            # [v3.3-c]
  pt <- tryCatch(metafor::permutest(mr_uni, iter = CONFIG$perm_iter),
                 error = function(e) NULL)
  if (is.null(pt)) return(NA_real_)
  as.numeric(pt$pval[2])
}

# ---- Leave-one-out GLMM manual (refit por estudo) ----------------------------
glmm_loo <- function(df) {
  do.call(rbind, lapply(seq_len(nrow(df)), function(i) {
    f <- tryCatch(fit_metaprop(df[-i, , drop = FALSE]), error = function(e) NULL)
    if (is.null(f))
      return(data.frame(omitted = df$study[i], prev = NA, lo = NA, hi = NA, I2 = NA))
    data.frame(omitted = df$study[i],
               prev = plogis(f$TE.random) * 100,
               lo   = plogis(f$lower.random) * 100,
               hi   = plogis(f$upper.random) * 100,
               I2   = f$I2 * 100)
  }))
}

FCOLS <- c("studlab", "event", "n", "effect", "ci")
FLABS <- c("Study", NA, NA, "Proportion (%)", NA)  # [v3.3-f / v3.5-b]
SMLAB <- "Proportion (%)\nGLMM, random effects"

docx_lines <- function(doc, obj) {
  for (ln in capture.output(print(obj))) {
    if (!nzchar(ln)) ln <- " "
    doc <- officer::body_add_fpar(
      doc, officer::fpar(officer::ftext(
        ln, officer::fp_text(font.family = "Courier New", font.size = 8))))
  }
  doc
}
docx_append <- function(doc, obj) officer::body_add_par(docx_lines(doc, obj), " ")
docx_single <- function(path, obj) {
  doc <- docx_lines(officer::read_docx(), obj)
  print(doc, target = path)
}

# ---- Leitura da fonte de dados -----------------------------------------------
# [v3-9] CSV congelado tem prioridade sobre a planilha publica.
frozen_files <- if (!is.null(CONFIG$frozen_dir) && dir.exists(CONFIG$frozen_dir))
  list.files(CONFIG$frozen_dir, pattern = "\\.csv$", full.names = TRUE) else character(0)
if (length(frozen_files) > 0) {                         # [v3.3-b] multi-aba
  logmsg("Fonte: CSVs congelados em '%s' (%d abas)", CONFIG$frozen_dir, length(frozen_files))
  sheetsnames <- tools::file_path_sans_ext(basename(frozen_files))
  ma <- setNames(lapply(frozen_files, function(f)
    as.data.frame(utils::read.csv(f, stringsAsFactors = FALSE, check.names = FALSE, encoding = "UTF-8"))),
    sheetsnames)
} else if (!is.null(CONFIG$csv_frozen) && file.exists(CONFIG$csv_frozen)) {
  logmsg("Fonte: CSV congelado '%s'", CONFIG$csv_frozen)
  nm <- tools::file_path_sans_ext(basename(CONFIG$csv_frozen))
  ma <- setNames(list(as.data.frame(utils::read.csv(CONFIG$csv_frozen,
                                                    stringsAsFactors = FALSE))), nm)
  sheetsnames <- nm
} else {
  sheetsnames <- googlesheets4::sheet_names(CONFIG$gs_url)
  logmsg("Fonte: Google Sheet. Abas encontradas: %s", paste(sheetsnames, collapse = ", "))
  ma <- lapply(sheetsnames, function(x)
    as.data.frame(googlesheets4::read_sheet(CONFIG$gs_url, sheet = x)))
  names(ma) <- sheetsnames
}

# [v3.3-b] Snapshot dos dados efetivamente analisados (1 CSV por aba)
exec_dir <- file.path(CONFIG$out_dir, "_Execucao")            # [v3.4]
snap_dir <- file.path(exec_dir, "data_snapshot")
dir.create(snap_dir, showWarnings = FALSE, recursive = TRUE)
for (nm in names(ma))
  utils::write.csv(ma[[nm]], file.path(snap_dir, paste0(nm, ".csv")), row.names = FALSE)
writeLines(format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), file.path(snap_dir, "timestamp.txt"))
logmsg("Snapshot dos dados gravado em %s", snap_dir)

core_cols <- c(CONFIG$col_event, CONFIG$col_n, CONFIG$col_study)
resumo <- list()

for (outcome in sheetsnames) {
  
  logmsg("==== DESFECHO: %s ====", outcome)
  df <- ma[[outcome]]
  # [v3.4] Uma pasta por desfecho, com subpastas por tipo de arquivo
  safe <- gsub("_+", "_", gsub("[^A-Za-z0-9_-]", "_", outcome))
  safe <- gsub("^_|_$", "", safe)
  outcome_dir <- file.path(CONFIG$out_dir, safe)
  dirs <- c(fig = "Figuras", tab = "Tabelas", doc = "Relatorios")
  for (d in dirs) dir.create(file.path(outcome_dir, d), showWarnings = FALSE, recursive = TRUE)
  out <- function(type, name) file.path(outcome_dir, dirs[[type]], paste0(safe, "_", name))
  logmsg("  Saidas em: %s", outcome_dir)
  doc <- officer::read_docx()
  
  faltando <- setdiff(core_cols, names(df))
  if (length(faltando) > 0) {
    logmsg("  PULADA — faltam colunas: %s", paste(faltando, collapse = ", ")); next
  }
  names(df)[match(core_cols, names(df))] <- c("event", "n", "study")
  
  # coercao explicita de tipos
  ev_raw <- df$event; n_raw <- df$n
  df$event <- suppressWarnings(as.numeric(as.character(df$event)))
  df$n     <- suppressWarnings(as.numeric(as.character(df$n)))
  coerc_bad <- (is.na(df$event) & !is.na(ev_raw) & nzchar(as.character(ev_raw))) |
    (is.na(df$n)     & !is.na(n_raw)  & nzchar(as.character(n_raw)))
  if (any(coerc_bad))
    logmsg("  [AVISO] %d linha(s) com event/n nao numerico descartada(s): %s",
           sum(coerc_bad), paste(df$study[coerc_bad], collapse = ", "))
  df <- df[!is.na(df$event) & !is.na(df$n), , drop = FALSE]
  
  # validacao de sanidade: inteiros nao-negativos e event <= n
  viol <- with(df, event < 0 | n <= 0 | event > n)
  if (any(viol, na.rm = TRUE)) {
    logmsg("  [AVISO] %d linha(s) com event>n ou n<=0 descartada(s): %s",
           sum(viol, na.rm = TRUE), paste(df$study[which(viol)], collapse = ", "))
    df <- df[!viol, , drop = FALSE]
  }
  
  k <- nrow(df)
  if (k < 2) { logmsg("  PULADA — apenas %d estudo(s) valido(s).", k); next }
  
  # ---- Modelo principal (GLMM/PLOGIT) ----------------------------------------
  fit <- tryCatch(fit_metaprop(df), error = function(e) {
    logmsg("  ERRO no modelo principal: %s", conditionMessage(e)); NULL })
  if (is.null(fit)) next
  
  prev  <- plogis(fit$TE.random) * 100
  pi_lo <- plogis(fit$lower.predict) * 100          # [v3-8]
  pi_hi <- plogis(fit$upper.predict) * 100
  logmsg("  k=%d | prev=%.1f%% [%.1f-%.1f] | I2=%.1f%% | tau2=%.3f | PI [%.1f-%.1f]",
         k, prev, plogis(fit$lower.random) * 100, plogis(fit$upper.random) * 100,
         fit$I2 * 100, fit$tau2, pi_lo, pi_hi)
  doc <- docx_append(doc, summary(fit))
  
  # [v3-7] Sensibilidade IV + logit + HKSJ
  prev_hk <- ic_hk_lo <- ic_hk_hi <- NA_real_
  fit_hk <- tryCatch(fit_metaprop_hksj(df), error = function(e) NULL)
  if (!is.null(fit_hk)) {
    prev_hk  <- plogis(fit_hk$TE.random) * 100
    ic_hk_lo <- plogis(fit_hk$lower.random) * 100
    ic_hk_hi <- plogis(fit_hk$upper.random) * 100
    logmsg("  [SENSIBILIDADE HKSJ] prev=%.1f%% [%.1f-%.1f] (vs GLMM Wald)",
           prev_hk, ic_hk_lo, ic_hk_hi)
    doc <- docx_append(doc, summary(fit_hk))
  }
  
  xl_main <- forest_xlim(fit)                                # [v3.5-a]
  save_plot(out("fig", "Forestplot"), function()
    forest(fit, layout = "RevMan5", leftcols = FCOLS, leftlabs = FLABS,
           colgap = "3mm", pscale = 100, pooled.events = TRUE, pooled.totals = TRUE,
           colgap.forest.left = "6mm", just = "center", col.square = "darkblue",
           col.square.lines = "black", sortvar = TE, xlim = xl_main,
           smlab = SMLAB, digits = 1, digits.tau2 = 3, squaresize = 0.5),
    height = fig_height(k + 6))
  
  # [v3.2-e] Abas de sensibilidade: encerrar apos modelo principal + LOO
  is_sens <- outcome %in% CONFIG$sensitivity_sheets

  # ---- Subgrupos (confirmatorio + exploratorios), tau comum ------------------
  sg_rows <- list()
  for (sg in if (is_sens) character(0) else resolve_subgroups(df, c("event", "n", "study"))) {
    dfg <- df[!is.na(df[[sg]]) & nzchar(as.character(df[[sg]])), , drop = FALSE]
    obj <- tryCatch(fit_metaprop(dfg, subgroup = dfg[[sg]], tau.common = TRUE),
                    error = function(e) { logmsg("  subgrupo '%s' falhou: %s",
                                                 sg, conditionMessage(e)); NULL })
    if (is.null(obj)) next
    sg_role <- if (!is.null(CONFIG$subgroup_roles[sg]) && !is.na(CONFIG$subgroup_roles[sg]))
      unname(CONFIG$subgroup_roles[sg]) else "exploratory"
    sg_lab  <- if (!is.na(CONFIG$subgroup_labels[sg])) unname(CONFIG$subgroup_labels[sg]) else sg
    logmsg("  Subgrupo '%s' [%s] (k=%d, tau.common): Q entre = %.2f (df=%d), p = %s",
           sg_lab, toupper(sg_role), nrow(dfg), obj$Q.b.random, obj$df.Q.b.random,
           formatC(obj$pval.Q.b.random, digits = 4, format = "f"))
    doc <- docx_append(doc, summary(obj))
    kw <- unname(obj$k.w)                                  # [v3.3-e]
    if (any(kw < CONFIG$min_k_level))
      logmsg("  [AVISO] '%s': nivel(is) com k < %d (%s) — estimativa por nivel instavel.",
             sg_lab, CONFIG$min_k_level,
             paste(sprintf("%s=%d", obj$subgroup.levels, kw)[kw < CONFIG$min_k_level], collapse = ", "))
    # [v3.2-c] Tabela por nivel para o material suplementar
    lv <- obj$subgroup.levels
    sg_rows[[sg]] <- data.frame(
      subgroup = sg_lab, role = sg_role, level = lv,
      k     = as.integer(unname(obj$k.w)),
      prev  = round(plogis(unname(obj$TE.random.w)) * 100, 2),
      ci_lo = round(plogis(unname(obj$lower.random.w)) * 100, 2),
      ci_hi = round(plogis(unname(obj$upper.random.w)) * 100, 2),
      I2_within = round(unname(obj$I2.w) * 100, 1),
      Q_between = round(obj$Q.b.random, 2), df_between = obj$df.Q.b.random,
      p_between = signif(obj$pval.Q.b.random, 4),
      stringsAsFactors = FALSE, row.names = NULL)
    local({
      obj_l <- obj
      xl_sg <- forest_xlim(obj_l)                            # [v3.5-c]
      nlev <- length(obj_l$subgroup.levels)
      save_plot(out("fig", paste0("Subgroup_", sg_lab)), function()
        forest(obj_l, layout = "RevMan5", leftcols = FCOLS, leftlabs = FLABS,
               colgap = "3mm", pscale = 100, pooled.events = TRUE, pooled.totals = TRUE,
               colgap.forest.left = "6mm", just = "center", col.square = "darkblue",
               col.square.lines = "black", sortvar = TE, xlim = xl_sg,
               smlab = SMLAB, digits = 1, digits.tau2 = 3, squaresize = 0.5,
               print.subgroup.name = FALSE, test.subgroup = TRUE,
               resid.hetstat = FALSE),  # [v3.5-g] Q residual do GLMM instavel
        height = fig_height(nrow(dfg) + 4 * nlev + 8))
    })
  }
  
  if (length(sg_rows))
    write.csv(do.call(rbind, sg_rows), out("tab", "Subgroups.csv"), row.names = FALSE)

  # ---- Leave-one-out ---------------------------------------------------------
  loo <- tryCatch(metainf(update(fit, prediction = FALSE), pooled = "random"),  # [v3.5-d]
                  error = function(e) NULL)
  if (!is.null(loo)) {
    docx_single(out("doc", "Leave-one-out.docx"), loo)
    v_loo <- plogis(c(loo$lower, loo$upper)) * 100           # [v3.5-d]
    v_loo <- v_loo[is.finite(v_loo)]
    xl_loo <- c(max(0, floor(min(v_loo) / 5) * 5), min(100, ceiling(max(v_loo) / 5) * 5))
    save_plot(out("fig", "Leave-one-out"), function()
      forest(loo, col.square = "darkblue", col.diamond = "gray", pscale = 100,
             leftcols = "studlab", leftlabs = "Omitted study",
             rightcols = c("effect", "ci", "I2"),
             rightlabs = c("Proportion (%)", "95% CI", "I2"),
             prediction = FALSE, details = FALSE, xlim = xl_loo,
             smlab = "", digits = 1, squaresize = 0.5,
             colgap.right = "6mm", just = "center"),
      height = fig_height(k + 5))
  }
  if (isTRUE(CONFIG$loo_manual)) {
    loo_m <- tryCatch(glmm_loo(df), error = function(e) NULL)
    if (!is.null(loo_m)) {
      write.csv(loo_m, out("tab", "Leave-one-out_GLMM_manual.csv"),
                row.names = FALSE)
      rng <- range(loo_m$prev, na.rm = TRUE)
      logmsg("  LOO GLMM manual: prevalencia entre %.1f%% e %.1f%% (omitindo %s / %s)",
             rng[1], rng[2],
             loo_m$omitted[which.min(loo_m$prev)],
             loo_m$omitted[which.max(loo_m$prev)])
      if (!is.null(loo)) {
        mi <- plogis(loo$TE) * 100
        dif <- max(abs(range(mi, na.rm = TRUE) - rng), na.rm = TRUE)
        if (is.finite(dif) && dif > 0.5)
          logmsg("  [AVISO] LOO metainf difere do GLMM manual em ate %.2f p.p. — usar o manual.", dif)
      }
    }
  }
  
  # ---- Vies de publicacao: funnel + Peters (SEM trim-and-fill) ---------------
  peters_p <- NA_real_
  if (is_sens) {
    logmsg("  Aba de sensibilidade: funnel/Peters e meta-regressao nao se aplicam.")
  } else if (k >= CONFIG$min_k_bias) {
    fxlim <- pad_xlim(fit$TE, left = 0.35, right = 0.18)
    save_plot(out("fig", "FunnelPlot"), function()
      funnel(fit, studlab = TRUE, bg = "red", cex = 2, cex.studlab = 0.6,
             random = TRUE, common = FALSE, backtransf = FALSE, xlim = fxlim))
    
    peters <- tryCatch(metabias(fit, method.bias = "peters"), error = function(e) NULL)
    if (!is.null(peters)) {
      pv <- suppressWarnings(as.numeric(peters$pval)[1])
      if (length(pv) && !is.na(pv)) peters_p <- pv
      # [v3.1 HOTFIX] metabias() NAO expoe $k (peters$k = NULL -> if() estoura
      # fora de tryCatch e aborta o desfecho). k usado = df + 2 (Peters: intercepto
      # + inclinacao); com os 3 zeros na escala logit isso da 7 de 10.
      k_used <- tryCatch(peters$df + 2L, error = function(e) NA_integer_)
      if (length(k_used) != 1 || is.na(k_used)) k_used <- NA_integer_
      logmsg("  Teste de Peters: p = %s | estudos usados = %s de %d",
             formatC(peters_p, digits = 3, format = "f"),
             ifelse(is.na(k_used), "?", k_used), k)
      if (isTRUE(k_used < k))
        logmsg("  [AVISO] Peters usou %d/%d estudos (celulas-zero excluidas) — reportar no texto.",
               k_used, k)
      docx_single(out("doc", "PetersTest.docx"), peters)
    }
    # [v3-5] trim-and-fill REMOVIDO: reajusta por inverse-variance (nao pelo GLMM)
    # e nao e recomendado p/ proporcoes. Assimetria de funnel em proporcao unica
    # reflete relacao proporcao-variancia, nao necessariamente vies de publicacao.
  } else {
    logmsg("  Vies/funnel PULADOS (k=%d < %d).", k, CONFIG$min_k_bias)
  }
  
  # ---- Meta-regressao: PRIMARIA rma.glmm + permutacao IV-logit (sensib.) -----
  covtab <- if (is_sens) data.frame(cov = character(0), role = character(0)) else resolve_covariates(df)
  metareg_out <- character(0)
  perm_tab <- data.frame(cov = character(0), role = character(0),
                         k_cov = integer(0), beta = numeric(0), se = numeric(0),
                         z = numeric(0), p_glmm = numeric(0),
                         p_perm = numeric(0), stringsAsFactors = FALSE)
  
  if (nrow(covtab) > 0) for (r in seq_len(nrow(covtab))) {
    cov  <- covtab$cov[r]; role <- covtab$role[r]
    k_cov <- sum(!is.na(df[[cov]]))
    if (k_cov < k)                                         # [v3.3-g]
      logmsg("  covariavel '%s': k_cov=%d de %d (sem dado: %s)", cov, k_cov, k,
             paste(df$study[is.na(df[[cov]])], collapse = ", "))
    if (k_cov < CONFIG$min_k_per_cov) {
      logmsg("  metareg '%s' (%s) PULADA (k_cov=%d < %d).",
             cov, role, k_cov, CONFIG$min_k_per_cov); next
    }
    # PRIMARIA: rma.glmm via meta::metareg (SEM correcao de continuidade)
    mr <- tryCatch(metareg(fit, as.formula(paste0("~", cov))),
                   error = function(e) { logmsg("  metareg '%s' falhou: %s",
                                                cov, conditionMessage(e)); NULL })
    if (is.null(mr)) next
    p_glmm <- mr$pval[2]                                   # [v3-4] R^2 removido
    # SENSIBILIDADE: permutacao no ramo IV-logit (cc nos zeros; declarar)
    p_perm <- perm_pval_ivlogit(df, cov)
    logmsg("  metareg ~%s (%s, k_cov=%d): p_glmm=%.4f | p_perm(IVlogit)=%s",
           cov, role, k_cov, p_glmm,
           ifelse(is.na(p_perm), "NA", formatC(p_perm, digits = 4, format = "f")))
    docx_single(out("doc", paste0("MetaReg_", cov, ".docx")), summary(mr))
    # [v3.2-d] beta/SE/z do moderador (escala logit) p/ tabela suplementar
    perm_tab <- rbind(perm_tab, data.frame(cov = cov, role = role, k_cov = k_cov,
                                           beta = as.numeric(mr$beta[2]),
                                           se = as.numeric(mr$se[2]),
                                           z = as.numeric(mr$zval[2]),
                                           p_glmm = p_glmm, p_perm = p_perm,
                                           stringsAsFactors = FALSE))
    
    lab <- nice_label(cov); bxlim <- pad_xlim(df[[cov]], left = 0.42, right = 0.15)
    # [v3.5-f] estudos com mesmas coordenadas: rotulo do 2o a direita
    # estudos com o mesmo valor da covariavel: rotulos alternados esq./dir.
    bx <- round(df[[cov]], 6); by <- df$event / df$n
    pos_b <- rep(2, nrow(df))
    for (g in unique(bx[!is.na(bx)])) {
      idx <- which(bx == g); idx <- idx[order(by[idx])]
      if (length(idx) > 1) pos_b[idx] <- rep(c(2, 4), length.out = length(idx))
    }
    local({ mr_l <- mr; lab_l <- lab; xl <- bxlim; pos_l <- pos_b
    save_plot(out("fig", paste0("Bubble_", cov)), function()
      bubble(mr_l, xlab = lab_l, ylab = "Proportion",
             studlab = TRUE, cex.studlab = 0.65, xlim = xl,
             pos.studlab = pos_l,
             col = "darkblue", bg = "lightblue")) })
  }
  
  # [v3.1-3] Multiplicidade: Holm SO no conjunto EXPLORATORIO. A hipotese
  # confirmatoria unica (prespecificada no PROSPERO) e reportada SEM ajuste —
  # nao se penaliza a hipotese unica com a familia exploratoria.
  if (nrow(perm_tab) > 0) {
    perm_tab$p_perm_holm <- perm_tab$p_perm              # confirmatoria = sem ajuste
    is_expl <- perm_tab$role == "exploratory"
    if (any(is_expl))
      perm_tab$p_perm_holm[is_expl] <-
      p.adjust(perm_tab$p_perm[is_expl], method = "holm")
    write.csv(perm_tab, out("tab", "MetaReg_pvalues.csv"), row.names = FALSE)
    for (i in seq_len(nrow(perm_tab)))
      logmsg("  [Holm] %s (%s): p_perm=%.4f -> Holm=%.4f",
             perm_tab$cov[i], perm_tab$role[i],
             perm_tab$p_perm[i], perm_tab$p_perm_holm[i])
    metareg_out <- sprintf("%s[%s](glmm=%.3f;permHolm=%.3f)",
                           perm_tab$cov, substr(perm_tab$role, 1, 4),
                           perm_tab$p_glmm, perm_tab$p_perm_holm)
    doc <- docx_append(doc, perm_tab)
  }
  
  print(doc, target = out("doc", "Resultados.docx"))
  resumo[[outcome]] <- data.frame(
    desfecho = outcome, k = k, prevalencia = round(prev, 1),
    ic_inf = round(plogis(fit$lower.random) * 100, 1),
    ic_sup = round(plogis(fit$upper.random) * 100, 1),
    I2 = round(fit$I2 * 100, 1), tau2 = round(fit$tau2, 3),          # [v3-8]
    PI_inf = round(pi_lo, 1), PI_sup = round(pi_hi, 1),             # [v3-8]
    prev_HKSJ = round(prev_hk, 1),                                  # [v3-7]
    ic_HKSJ_inf = round(ic_hk_lo, 1), ic_HKSJ_sup = round(ic_hk_hi, 1),
    peters_p = round(peters_p, 3),
    subgrupos = if (length(sg_rows)) paste(unique(sprintf("%s(p=%.4f)",
      do.call(rbind, sg_rows)$subgroup, do.call(rbind, sg_rows)$p_between)),
      collapse = "; ") else "",
    metareg = paste(metareg_out, collapse = "; "), stringsAsFactors = FALSE)
}

if (length(resumo) > 0) {
  tab <- do.call(rbind, resumo)
  write.csv(tab, file.path(CONFIG$out_dir, "resumo_desfechos.csv"), row.names = FALSE)
  logmsg("Concluido. Resumo salvo em resumo_desfechos.csv (%d desfechos).", nrow(tab))
  print(tab)
} else logmsg("Nenhum desfecho valido foi analisado.")

# [v3-9] Ambiente de execucao para reprodutibilidade
writeLines(capture.output(sessionInfo()),
           file.path(exec_dir, "sessionInfo.txt"))
logmsg("sessionInfo() gravado em _Execucao/sessionInfo.txt")
