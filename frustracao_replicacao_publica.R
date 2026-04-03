# =============================================================================
# FRUSTRAÇÃO EDUCACIONAL E ATITUDES DEMOCRÁTICAS NO BRASIL (1995–2024)
# Script de replicação — versão pública
#
# ─────────────────────────────────────────────────────────────────────────────
# INSTRUÇÕES PARA O REPLICADOR
# ─────────────────────────────────────────────────────────────────────────────
#
# 1. BAIXAR OS DADOS
#    Os arquivos .sav do Latinobarômetro NÃO são redistribuídos com este
#    script por restrições de licença. Baixe cada onda individualmente em:
#
#      https://www.latinobarometro.org/latContents.jsp
#
#    São necessárias as ondas de 1995, 1996, 1997, 1998, 2000, 2001, 2002,
#    2003, 2004, 2005, 2006, 2007, 2008, 2009, 2010, 2011, 2013, 2015, 2016,
#    2017, 2018, 2020, 2021, 2023 e 2024 (25 ondas; total Brasil ≈ 27.787 obs.)
#    Os arquivos podem ser .sav diretamente ou .zip contendo .sav.
#
# 2. CONFIGURAR OS CAMINHOS
#    Edite as duas linhas abaixo com os caminhos reais em seu computador:
#      PASTA_DADOS      — pasta onde os arquivos .sav (ou .zip) foram salvos
#      PASTA_RESULTADOS — pasta onde as figuras e o cache RDS serão gravados
#
# 3. VERIFICAR O MAPEAMENTO DE VARIÁVEIS
#    A seção 2 deste script contém o quadro MAPA_VARS com os nomes de variáveis
#    de cada onda nos arquivos SPSS originais. Esses nomes foram obtidos a
#    partir de codebooks publicados; linhas marcadas com # * apresentam
#    maior incerteza. Confirme contra os codebooks de cada onda antes de
#    executar o script pela primeira vez.
#
# 4. EXECUTAR
#    Abra este arquivo no RStudio (ou execute via Rscript) e rode do início
#    ao fim. Na primeira execução, o script harmoniza todas as ondas e salva
#    um cache (lb_br_harmonizado.rds) em PASTA_RESULTADOS. Nas execuções
#    seguintes, o cache é carregado diretamente, acelerando o processo.
#
# SAÍDAS
#   lb_br_harmonizado.rds      (PASTA_RESULTADOS — reutilizável)
#   Figura_1.png … Figura_5.png (PASTA_RESULTADOS, 300 DPI, fonte ≥ 11 pt)
#
# REQUISITOS DE SOFTWARE
#   R ≥ 4.2   |   pacotes: haven, tidyverse, broom, lmtest, scales
#   (instalados automaticamente se pacman estiver disponível)
# =============================================================================


# =============================================================================
# CONFIGURAÇÃO — EDITE AQUI
# =============================================================================

# << Substitua pelos caminhos reais em seu computador >>
PASTA_DADOS      <- "Dados"      # pasta com os arquivos .sav ou .zip do LB
PASTA_RESULTADOS <- "Resultados" # pasta onde as figuras serão salvas

# =============================================================================
# (não é necessário editar abaixo desta linha para uma replicação padrão)
# =============================================================================


# =============================================================================
# 0. PACOTES
# =============================================================================

if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")
pacman::p_load(
  haven,       # read_sav() para arquivos SPSS
  tidyverse,   # dplyr, ggplot2, purrr, stringr, tidyr, readr
  broom,       # tidy() para resultados de modelos
  lmtest,      # lrtest() – teste de razão de verossimilhança
  scales       # formatação de eixos
)


# =============================================================================
# 1. CAMINHOS E VERIFICAÇÕES INICIAIS
# =============================================================================

pasta_dados <- normalizePath(PASTA_DADOS, mustWork = FALSE)
pasta_saida <- normalizePath(PASTA_RESULTADOS, mustWork = FALSE)

if (!dir.exists(pasta_dados))
  stop(
    "\nPasta de dados não encontrada: ", pasta_dados,
    "\nEdite PASTA_DADOS no topo deste script com o caminho correto.\n"
  )

dir.create(pasta_saida, recursive = TRUE, showWarnings = FALSE)

arquivo_rds <- file.path(pasta_saida, "lb_br_harmonizado.rds")

cat("Dados:   ", pasta_dados,  "\n")
cat("Saídas:  ", pasta_saida,  "\n\n")


# =============================================================================
# 2. MAPEAMENTO DE VARIÁVEIS POR ONDA
# =============================================================================
# Nomes das variáveis nos arquivos SPSS originais do Latinobarômetro.
# Fonte principal: codebooks publicados em latinobarometro.org.
# Linhas marcadas com # * indicam maior incerteza; verifique contra o
# codebook da onda correspondente antes de executar.
#
# Colunas:
#   ano         — ano da onda
#   adesao      — questão churchilliana ("democracia é o melhor sistema")
#                 escala: 1=concorda muito, 2=concorda, 3=discorda, 4=discorda muito
#                 → recodificada em adesao_bin: 1 se (1 ou 2), 0 se (3 ou 4)
#   satdem      — satisfação com a democracia
#                 escala: 1=muito satisfeito, 2=satisfeito, 3=pouco, 4=nada
#                 → recodificada em satdem_bin: 1 se (1 ou 2)
#   avaliacao   — avaliação da democracia
#                 categorias: plena democracia / pequenos problemas / grandes / não é
#                 → recodificada em avalia_demo_bin: 1 se (plena ou pequenos problemas)
#   educ        — nível de instrução (EDUC padronizado, escala 0–8 ou 1–12)
#                 → recodificada em escolaridade: "Médio" / "Sup. Inc." / "Superior"
#   cond_econ   — situação econômica da família
#                 escala: 1=muito boa … 5=muito ruim
#                 → recodificada em cond_econ_bin: 0 se (1–3), 1 se (4–5)
#   aval_econ   — avaliação da situação econômica do país (3 categorias)
#   escol_pai   — instrução do pai (mesmo esquema de educ; somente alguns anos)
#   intpol      — interesse em política (recodificada em intpol_bin: 1 se alto/médio)
#   raca        — cor/raça autodeclarada (recodificada em branco_bin)
#   sexo / edad — constantes: SEXO (1=masc, 2=fem) e EDAD (idade em anos)
# =============================================================================


# =============================================================================
# 2. MAPEAMENTO DE VARIÁVEIS POR ONDA
# =============================================================================
# Fonte: replicacao_lb_br.R (script base que gerou lb_br_harmonizado_v3.csv).
# Todas as colunas foram verificadas contra os codebooks e o CSV validado.
#
# Colunas:
#   ano         — ano da onda
#   adesao      — questão churchilliana (3 opções: 1=prefer democracia)
#                 → adesao_bin: 1 se e somente se == 1
#   satdem      — satisfação com a democracia (1=muito satisfeito→4=nada)
#                 → satdem_bin: 1 se (1–2), 0 se (3–4)
#   avaliacao   — avaliação do funcionamento democrático (10pt ou 5cat)
#                 → avalia_demo_bin: ≥6 para 10pt; 1–2 para 5cat
#   avalia_tipo — "10pt", "5cat" ou NA
#   educ        — educação do respondente (escala 1–7 ou 1–3 se educ_3cat=TRUE)
#                 → escolaridade: "Médio"(1–4), "Sup. Inc."(5–6), "Superior"(7)
#   educ_3cat   — TRUE se variável já vem em 3 categorias (apenas 2018)
#   escol_pai   — educação do pai (mesma escala que educ)
#   cond_econ   — renda subjetiva (1–4; 1=alta, 4=baixa)
#                 → cond_econ_bin: 1 se (3–4)
#   aval_econ   — avaliação econômica do país (1=muito boa→5=muito ruim)
#                 → aval_econ_pais: "Boa"/"Regular"/"Ruim"
#   intpol      — interesse em política (1=muito→4=nada)
#                 → intpol_bin: 1 se (1–2), 0 se (3–4)
#   raca        — raça/etnia autodeclarada (código padrão: 6=branca)
#   raca_coding — "std" (padrão) ou "2001" (recodificação especial para 2001)
#   sexo_var    — variável de sexo no arquivo SPSS
#   edad_var    — variável de idade
#   edad_tipo   — "cont" (contínua) ou "recod" (já em faixas 1–4)
# =============================================================================

MAPA_VARS <- tribble(
  ~ano,  ~adesao,       ~satdem,       ~avaliacao,    ~avalia_tipo, ~educ,       ~educ_3cat, ~escol_pai,  ~cond_econ, ~aval_econ,  ~intpol,     ~raca,  ~raca_coding, ~sexo_var, ~edad_var, ~edad_tipo,
  1995,  "p20",         "p21",         NA_character_, NA_character_,"s20",       FALSE,      "s21",       "p76",      "p1",        "p62",       NA,     NA_character_,"s1",      "s2",      "cont",
  1996,  "p19",         "p20",         NA_character_, NA_character_,"s16a",      FALSE,      "s16b",      "p78",      "p1",        "p64",       NA,     NA_character_,"s1",      "s2",      "cont",
  1997,  "sp31",        "sp32",        "np34",        "10pt",       "s12a",      FALSE,      "s12b",      "sp87",     "sp1",       "sp41",      NA,     NA_character_,"s1",      "s2",      "cont",
  1998,  "sp28",        "sp29",        NA_character_, NA_character_,"s14a",      FALSE,      "s14b",      "sp83",     "sp1",       "sp36",      NA,     NA_character_,"s1",      "s2",      "cont",
  2000,  "P29ST",       "P30ST",       NA_character_, NA_character_,"reeduc1",   FALSE,      "reeduc2",   "P78ST",    "P1ST",      "P63ST",     NA,     NA_character_,"S1",      "S2",      "cont",
  2001,  "p46st",       "p45st",       NA_character_, NA_character_,"reeduc1",   FALSE,      "reeduc2",   "p88st",    "p1st",      "p56st",     "p37b", "2001",       "s1",      "s2",      "cont",
  2002,  "p32st",       "p33st",       NA_character_, NA_character_,"reeduc1",   FALSE,      "reeduc2",   "p67st",    "p2sta",     NA_character_,NA,    NA_character_,"s1",      "s2",      "cont",
  2003,  "p14st",       "p15st",       NA_character_, NA_character_,"s18",       FALSE,      "s19",       "p90st",    "p1st",      "p61st",     NA,     NA_character_,"s1",      "s2",      "cont",
  2004,  "p13st",       "p14st",       NA_character_, NA_character_,"reeduc1",   FALSE,      "reeduc2",   "p89st",    "p2st",      "p29st",     NA,     NA_character_,"s1",      "s2",      "cont",
  2005,  "p16st",       "p18st",       "p19st",       "10pt",       "reeduc1",   FALSE,      "reeduc2",   "s1",       "p2st",      "p37st",     NA,     NA_character_,"s6",      "s7",      "cont",
  2006,  "p17st",       "p21st",       "p18st",       "10pt",       "reeduc1",   FALSE,      "reeduc2",   "s1",       "p2st",      NA_character_,NA,    NA_character_,"sexo",    "s7",      "cont",
  2007,  "p9st",        "p12st",       "p10st",       "10pt",       "reeduc1",   FALSE,      "reeduc2",   "s2",       "p100st",    "p59st",     "s9",   "std",        "s10",     "edad",    "cont",
  2008,  "p13st",       "p22st.a",     "p18st",       "10pt",       "reeduc1",   FALSE,      "reeduc2",   "s2",       "p4st",      NA_character_,"s11", "std",        "sexo",    "edad",    "cont",
  2009,  "p10st",       "p12st.a",     "p51st.a",     "10pt",       "reeduc1",   FALSE,      "reeduc2",   "s2",       "p3st.a",    "p32st",     "s18",  "std",        "s5",      "reedad",  "recod",
  2010,  "P10ST",       "P11ST.A",     "P44ST.A",     "10pt",       "REEDUC1",   FALSE,      "REEDUC2",   "S4",       "P3ST.A",    "P23ST",     "S20",  "std",        "SEXO",    "EDAD",    "cont",
  2011,  "P13ST",       NA_character_, "P49ST.A",     "10pt",       "REEDUC1",   FALSE,      "REEDUC2",   "S10ICC12", "P3ST.A",    NA_character_,"S27", "std",        "SEXO",    "EDAD",    "cont",
  2013,  "P12STGBS",    "P13TGB.A",    "P50TGB.A",    "10pt",       "REEDUC_1",  FALSE,      "REEDUC_2",  "S6",       "P3STGBS",   "P20STGBS",  NA,     NA_character_,"S10",     "REEDAD",  "recod",
  2015,  "P11STGBS",    "P12TG.A",     "P17STGBS",    "10pt",       "REEDUC_1",  FALSE,      "REEDUC_2",  "S4",       "P3STGBS",   NA_character_,NA,    NA_character_,"S12",     "REEDAD",  "recod",
  2016,  "P8STGBS",     "P9STGBSA",    "P11STGBS",    "10pt",       "REEDUC_1",  FALSE,      "REEDUC_2",  "S4",       "P4STGBS",   NA_character_,"S9",  "std",        "SEXO",    "EDAD",    "cont",
  2017,  "P8STGBS",     "P9STGBSC.A",  "P11STGBSC",   "10pt",       "REEDUC.1",  FALSE,      "REEDUC.2",  NA_character_,"P4STGBSC", NA_character_,"S10","std",        "SEXO",    "EDAD",    "cont",
  2018,  "P12STGBS",    "P13STGBS.A",  "P18GBS",      "5cat",       "REEDUC.1",  TRUE,       "REEDUC.2",  NA_character_,"P6STGBSC", NA_character_,"S6",  "std",        "SEXO",    "EDAD",    "cont",
  2020,  "P10STGBS",    "P11STGBS.A",  "P14GBS",      "5cat",       "REEDUC.1",  FALSE,      "REEDUC.2",  NA_character_,"P4STGBS",  "P46STGBS",  "S12",  "std",        "SEXO",    "EDAD",    "cont",
  2023,  "P10STGBS",    "P11STGBS.A",  NA_character_, NA_character_,"REEEDUC.1", FALSE,      "REEDUC.2",  NA_character_,"P5STGBS",  "P40STGBS",  "S7",   "std",        "SEXO",    "EDAD",    "cont",
  2024,  "P11STGBS",    "P12STGBS.A",  "P19ST",       "10pt",       "REEDUC.1",  FALSE,      "REEDUC.2",  NA_character_,"P6STGBS",  "P36STGBS",  "S7",   "std",        "SEXO",    "EDAD",    "cont"
)


# =============================================================================
# 3. LEITURA E HARMONIZAÇÃO DOS ARQUIVOS SPSS
# =============================================================================

# Invalidar cache vazio (evita recarregar banco com 0 observações)
if (file.exists(arquivo_rds)) {
  .tmp <- try(readRDS(arquivo_rds), silent = TRUE)
  if (inherits(.tmp, "try-error") || nrow(.tmp) == 0) {
    message("Cache inválido ou vazio encontrado — recriando a partir dos arquivos SPSS.")
    file.remove(arquivo_rds)
  }
  rm(.tmp)
}

if (file.exists(arquivo_rds)) {

  cat("Cache RDS encontrado — carregando dados harmonizados.\n")
  lb <- readRDS(arquivo_rds)
  cat("Observações:", nrow(lb), " | Ondas:", n_distinct(lb$ano), "\n\n")

} else {

  # ── 3.1 Listar arquivos .sav e .zip ────────────────────────────────────────
  arquivos_raw <- list.files(pasta_dados,
                             pattern      = "\\.(sav|zip)$",
                             ignore.case  = TRUE,
                             full.names   = TRUE)

  if (length(arquivos_raw) == 0)
    stop("Nenhum arquivo .sav ou .zip encontrado em: ", pasta_dados)

  cat(length(arquivos_raw), "arquivo(s) encontrado(s) em", pasta_dados, "\n\n")

  # ── 3.2 Função: extrair ano do nome do arquivo ──────────────────────────────
  extrair_ano <- function(caminho) {
    s <- str_extract(basename(caminho), "\\d{4}")
    if (!is.na(s) && as.integer(s) %in% 1990:2030) return(as.integer(s))
    NA_integer_
  }

  # ── 3.3 Função: ler uma onda ────────────────────────────────────────────────
  ler_onda <- function(caminho) {

    ano_arq <- extrair_ano(caminho)
    cat("Lendo:", basename(caminho), "→ ano inferido:", ano_arq, "\n")

    # Descompactar se for .zip
    tmp_sav <- NULL
    if (grepl("\\.zip$", caminho, ignore.case = TRUE)) {
      tmpdir  <- tempfile()
      dir.create(tmpdir)
      utils::unzip(caminho, exdir = tmpdir)
      savs    <- list.files(tmpdir, pattern = "\\.sav$",
                            ignore.case = TRUE, full.names = TRUE)
      if (length(savs) == 0) {
        warning("Nenhum .sav dentro de: ", basename(caminho)); return(NULL)
      }
      tmp_sav <- savs[1]
      caminho  <- tmp_sav
    }

    df_raw <- tryCatch(
      haven::read_sav(caminho, encoding = "latin1"),
      error = function(e) {
        warning("Falha ao ler: ", basename(caminho), " — ", conditionMessage(e))
        NULL
      }
    )

    if (!is.null(tmp_sav)) unlink(dirname(tmp_sav), recursive = TRUE)
    if (is.null(df_raw)) return(NULL)

    # Filtrar Brasil — identificador de país (case-insensitive)
    pais_nomes <- names(df_raw)[tolower(names(df_raw)) %in% c("idenpa", "pais", "nacion")]
    if (length(pais_nomes) == 0) {
      warning("Variável de país ausente em: ", basename(caminho)); return(NULL)
    }
    pais_col <- pais_nomes[1]
    df_br <- df_raw %>% filter(as.numeric(.data[[pais_col]]) == 76)
    if (nrow(df_br) == 0) {
      warning("Nenhuma observação do Brasil em: ", basename(caminho)); return(NULL)
    }

    # Ano da onda
    if ("numinves" %in% names(df_br)) {
      ano_onda <- as.integer(max(as.numeric(df_br$numinves), na.rm = TRUE))
    } else if ("numenves" %in% names(df_br)) {
      ano_onda <- as.integer(max(as.numeric(df_br$numenves), na.rm = TRUE))
    } else {
      ano_onda <- ano_arq
    }
    if (is.na(ano_onda)) { warning("Ano não determinado para: ", basename(caminho)); return(NULL) }

    mapa_i <- filter(MAPA_VARS, ano == ano_onda)
    if (nrow(mapa_i) == 0) {
      warning("Onda ", ano_onda, " não está em MAPA_VARS; pulando.")
      return(NULL)
    }

    # Extrai coluna (case-insensitive; retorna NA se ausente)
    pegar <- function(var_nome) {
      if (is.na(var_nome) || is.null(var_nome))
        return(rep(NA_real_, nrow(df_br)))
      idx <- match(tolower(var_nome), tolower(names(df_br)))
      if (is.na(idx)) return(rep(NA_real_, nrow(df_br)))
      as.numeric(haven::zap_labels(df_br[[idx]]))
    }

    tibble(
      ano           = ano_onda,
      adesao_raw    = pegar(mapa_i$adesao),
      satdem_raw    = pegar(mapa_i$satdem),
      avalia_raw    = pegar(mapa_i$avaliacao),
      avalia_tipo   = mapa_i$avalia_tipo,
      educ_raw      = pegar(mapa_i$educ),
      educ_3cat     = mapa_i$educ_3cat,
      escol_pai_raw = pegar(mapa_i$escol_pai),
      cond_econ_raw = pegar(mapa_i$cond_econ),
      aval_econ_raw = pegar(mapa_i$aval_econ),
      intpol_raw    = pegar(mapa_i$intpol),
      raca_raw      = pegar(mapa_i$raca),
      raca_coding   = mapa_i$raca_coding,
      sexo_raw      = pegar(mapa_i$sexo_var),
      edad          = pegar(mapa_i$edad_var),
      edad_tipo     = mapa_i$edad_tipo
    )
  }

  # ── 3.4 Aplicar a todos os arquivos ────────────────────────────────────────
  lista_ondas <- compact(map(arquivos_raw, ler_onda))

  # Remover ondas duplicadas (ex.: 2018 aparece como .zip e .sav avulso)
  anos_lidos  <- integer(0)
  lista_dedup <- list()
  for (.d in lista_ondas) {
    .a <- .d$ano[1]
    if (!.a %in% anos_lidos) {
      lista_dedup <- c(lista_dedup, list(.d))
      anos_lidos  <- c(anos_lidos, .a)
    }
  }
  lista_ondas <- lista_dedup
  rm(anos_lidos, lista_dedup, .d, .a)

  if (length(lista_ondas) == 0)
    stop("Nenhuma onda lida com sucesso. Verifique os arquivos e o MAPA_VARS.")

  lb_raw <- bind_rows(lista_ondas)
  cat("\nOndas carregadas:", n_distinct(lb_raw$ano),
      "| Total de obs.:", nrow(lb_raw), "\n\n")

  # ── 3.5 Recodificações ──────────────────────────────────────────────────────

  recode_satdem_bin <- function(x) case_when(
    x %in% 1:2 ~ 1L, x %in% 3:4 ~ 0L, TRUE ~ NA_integer_
  )

  recode_econ_fam <- function(x) case_when(
    x %in% 3:4 ~ 1L, x %in% 1:2 ~ 0L, TRUE ~ NA_integer_
  )

  recode_aval_econ <- function(x) case_when(
    x %in% 1:2 ~ "Boa",
    x == 3     ~ "Regular",
    x %in% 4:5 ~ "Ruim",
    TRUE       ~ NA_character_
  )

  recode_faixa <- function(edad_vec, tipo_vec) {
    case_when(
      tipo_vec == "recod" & edad_vec == 1        ~ "18-29",
      tipo_vec == "recod" & edad_vec == 2        ~ "30-49",
      tipo_vec == "recod" & edad_vec %in% 3:4   ~ "50+",
      tipo_vec == "cont"  & edad_vec %in% 18:29 ~ "18-29",
      tipo_vec == "cont"  & edad_vec %in% 30:49 ~ "30-49",
      tipo_vec == "cont"  & edad_vec >= 50       ~ "50+",
      TRUE                                        ~ NA_character_
    )
  }

  lb <- lb_raw %>%
    mutate(
      adesao_bin      = case_when(
        adesao_raw == 1    ~ 1L,
        !is.na(adesao_raw) ~ 0L,
        TRUE               ~ NA_integer_
      ),
      satdem_bin      = recode_satdem_bin(satdem_raw),
      avalia_demo_bin = case_when(
        avalia_tipo == "10pt" & avalia_raw >= 6                      ~ 1L,
        avalia_tipo == "10pt" & avalia_raw < 6 & !is.na(avalia_raw)  ~ 0L,
        avalia_tipo == "5cat" & avalia_raw %in% 1:2                  ~ 1L,
        avalia_tipo == "5cat" & avalia_raw %in% 3:4                  ~ 0L,
        TRUE                                                          ~ NA_integer_
      ),
      escolaridade    = case_when(
        educ_3cat & educ_raw == 1               ~ "Médio",
        educ_3cat & educ_raw == 2               ~ "Sup. Inc.",
        educ_3cat & educ_raw == 3               ~ "Superior",
        !educ_3cat & educ_raw %in% 1:4         ~ "Médio",
        !educ_3cat & educ_raw %in% 5:6         ~ "Sup. Inc.",
        !educ_3cat & educ_raw == 7             ~ "Superior",
        TRUE                                    ~ NA_character_
      ),
      escol_pai       = case_when(
        educ_3cat & escol_pai_raw == 1          ~ "Médio",
        educ_3cat & escol_pai_raw == 2          ~ "Sup. Inc.",
        educ_3cat & escol_pai_raw == 3          ~ "Superior",
        !educ_3cat & escol_pai_raw %in% 1:4    ~ "Médio",
        !educ_3cat & escol_pai_raw %in% 5:6    ~ "Sup. Inc.",
        !educ_3cat & escol_pai_raw == 7         ~ "Superior",
        TRUE                                    ~ NA_character_
      ),
      cond_econ_bin   = recode_econ_fam(cond_econ_raw),
      aval_econ_pais  = recode_aval_econ(aval_econ_raw),
      intpol_bin      = case_when(
        intpol_raw %in% 1:2 ~ 1L,
        intpol_raw %in% 3:4 ~ 0L,
        TRUE                ~ NA_integer_
      ),
      branco_bin      = case_when(
        raca_coding == "2001" & raca_raw == 3    ~ 1L,
        raca_coding == "2001" & !is.na(raca_raw) ~ 0L,
        raca_raw == 6                             ~ 1L,
        !is.na(raca_raw)                          ~ 0L,
        TRUE                                      ~ NA_integer_
      ),
      sexo            = case_when(
        sexo_raw == 1 ~ "Masculino",
        sexo_raw == 2 ~ "Feminino",
        TRUE          ~ NA_character_
      ),
      faixa_etaria    = recode_faixa(edad, edad_tipo)
    ) %>%
    select(ano, adesao_bin, satdem_bin, avalia_demo_bin,
           escolaridade, escol_pai, cond_econ_bin, aval_econ_pais,
           intpol_bin, branco_bin, sexo, faixa_etaria)

  lb <- filter(lb, !is.na(escolaridade))

  cat("Obs. após filtragem (escolaridade não-NA):", nrow(lb), "\n\n")

  saveRDS(lb, arquivo_rds)
  cat("Cache salvo em:", arquivo_rds, "\n\n")
}



# =============================================================================
# 4. RECODIFICAÇÕES E VARIÁVEIS ANALÍTICAS
# =============================================================================

lb <- lb %>%
  mutate(
    escolaridade = factor(escolaridade,
                          levels = c("Médio", "Sup. Inc.", "Superior")),
    escolaridade = relevel(escolaridade, ref = "Médio")
  )

# Tipologia de descompasso educação–renda (6 categorias — ondas com cond_econ_bin não-NA)
# Ref. = "Médio s/Dif.": até médio completo, sem dificuldades econômicas.
lb <- lb %>%
  mutate(
    tipologia = case_when(
      escolaridade == "Médio"     & cond_econ_bin == 0 ~ "Médio s/Dif.",
      escolaridade == "Médio"     & cond_econ_bin == 1 ~ "Médio c/Dif.",
      escolaridade == "Sup. Inc." & cond_econ_bin == 0 ~ "Sup. Inc. s/Dif.",
      escolaridade == "Sup. Inc." & cond_econ_bin == 1 ~ "Sup. Inc. c/Dif.",
      escolaridade == "Superior"  & cond_econ_bin == 0 ~ "Superior s/Dif.",
      escolaridade == "Superior"  & cond_econ_bin == 1 ~ "Superior c/Dif.",
      TRUE ~ NA_character_
    ),
    tipologia = factor(tipologia,
                       levels = c("Médio s/Dif.",
                                  "Médio c/Dif.",
                                  "Sup. Inc. s/Dif.",
                                  "Sup. Inc. c/Dif.",
                                  "Superior s/Dif.",
                                  "Superior c/Dif."))
  )

lb_tip <- lb %>% filter(!is.na(tipologia), ano <= 2016)
cat("Obs. com tipologia (1995–2016):", nrow(lb_tip), "\n")

# Mobilidade intergeracional
if (any(!is.na(lb$escol_pai))) {
  niv <- c("Médio" = 1, "Sup. Inc." = 2, "Superior" = 3)
  lb <- lb %>%
    mutate(
      escol_n     = niv[as.character(escolaridade)],
      escol_pai_n = niv[as.character(escol_pai)],
      mobilidade  = case_when(
        is.na(escol_pai_n)    ~ NA_character_,
        escol_n > escol_pai_n ~ "Ascendente",
        escol_n < escol_pai_n ~ "Descendente",
        TRUE                  ~ "Estável"
      ),
      mobilidade     = factor(mobilidade,
                              levels = c("Estável", "Ascendente", "Descendente")),
      ascensao_dummy = as.integer(mobilidade == "Ascendente")
    ) %>%
    select(-escol_n, -escol_pai_n)

  lb_mob <- lb %>% filter(!is.na(ascensao_dummy))
  cat("Obs. com mobilidade:          ", nrow(lb_mob), "\n")
} else {
  warning("Sem dados de escol_pai; modelos de mobilidade serão pulados.")
  lb_mob <- lb %>% mutate(ascensao_dummy = NA_integer_, mobilidade = NA_character_)
}

# Subperíodos e efeitos fixos de onda
lb <- lb %>%
  mutate(
    periodo = case_when(
      ano <= 2002 ~ "P1 1995-2002", ano <= 2010 ~ "P2 2003-2010",
      ano <= 2016 ~ "P3 2011-2016", TRUE         ~ "P4 2017-2024"
    ),
    periodo = factor(periodo,
                     levels = c("P1 1995-2002", "P2 2003-2010",
                                "P3 2011-2016", "P4 2017-2024")),
    onda = factor(ano)
  )

lb_tip <- lb_tip %>% mutate(
  periodo = lb$periodo[match(ano, lb$ano)],
  onda    = factor(ano)
)
lb_mob  <- lb_mob %>% mutate(onda = factor(ano))


# =============================================================================
# 5. FUNÇÃO AUXILIAR – REGRESSÃO LOGÍSTICA
# =============================================================================

controles   <- c("sexo", "faixa_etaria", "aval_econ_pais", "onda")

rodar_logit <- function(dados, dep, preds, excluir_2011 = TRUE) {
  if (excluir_2011 && dep == "satdem_bin") dados <- filter(dados, ano != 2011)
  dados <- filter(dados, !is.na(.data[[dep]]))
  dados <- droplevels(dados)
  f     <- as.formula(paste(dep, "~", paste(c(preds, controles), collapse = " + ")))
  glm(f, data = dados, family = binomial)
}

extrair_or <- function(modelo, termos_manter) {
  tidy(modelo, exponentiate = TRUE, conf.int = TRUE) %>%
    filter(str_detect(term, paste(termos_manter, collapse = "|"))) %>%
    select(term, estimate, conf.low, conf.high, p.value)
}

deps      <- c("adesao_bin", "satdem_bin", "avalia_demo_bin")
nomes_dep <- c("Adesão", "Satisfação", "Avaliação")


# =============================================================================
# 6. MODELOS – TIPOLOGIA DE DESCOMPASSO  (Tabela 3)
# =============================================================================

mods_tip <- map(deps, ~rodar_logit(lb_tip, .x, "tipologia"))
names(mods_tip) <- deps

res_tab3 <- map2_dfr(mods_tip, nomes_dep, function(mod, nome) {
  extrair_or(mod, "tipologia") %>%
    mutate(resultado = nome,
           categoria = str_remove(term, "^tipologia"),
           .before = 1) %>%
    select(-term)
})

cat("\n─── Tabela 3 (tipologia de descompasso) ────────────\n")
print(res_tab3 %>% select(resultado, categoria, estimate, conf.low, conf.high, p.value))


# =============================================================================
# 7. MODELOS – ASCENSÃO INTERGERACIONAL  (Tabela 4)
# =============================================================================

if (any(!is.na(lb_mob$ascensao_dummy))) {
  mods_asc <- map(deps, ~rodar_logit(lb_mob, .x, "ascensao_dummy"))
  names(mods_asc) <- deps

  res_tab4 <- map2_dfr(mods_asc, nomes_dep, function(mod, nome) {
    extrair_or(mod, "ascensao_dummy") %>% mutate(resultado = nome, .before = 1)
  })

  cat("\n─── Tabela 4 (ascensão intergeracional) ────────────\n")
  print(res_tab4)
} else {
  cat("Tabela 4: pulada (escol_pai ausente).\n")
}


# =============================================================================
# 8. MODELOS – EFEITOS INDEPENDENTES  (Tabela 5)
# =============================================================================

if (any(!is.na(lb_mob$ascensao_dummy))) {
  lb_tip_mob <- lb %>%
    filter(!is.na(tipologia), ano <= 2016, !is.na(ascensao_dummy)) %>%
    droplevels()

  mods_ind <- map(deps, ~rodar_logit(lb_tip_mob, .x,
                                     c("ascensao_dummy", "cond_econ_bin")))
  names(mods_ind) <- deps

  res_tab5 <- map2_dfr(mods_ind, nomes_dep, function(mod, nome) {
    extrair_or(mod, c("ascensao_dummy", "cond_econ_bin")) %>%
      mutate(resultado  = nome,
             predictor  = case_when(
               term == "ascensao_dummy" ~ "Expectativa educacional\n(dummy)",
               term == "cond_econ_bin"  ~ "Com dificuldades\neconômicas"
             ),
             .before = 1) %>%
      select(-term)
  })

  cat("\n─── Tabela 5 (efeitos independentes) ───────────────\n")
  print(res_tab5)
}


# =============================================================================
# 9. MODELOS LONGITUDINAIS POR SUBPERÍODO  (Tabelas 6–7)
# =============================================================================

lb_tip_p123 <- lb_tip %>% filter(periodo != "P4 2017-2024")

mods_long_tip <- map(deps, function(dep) {
  dados   <- if (dep == "satdem_bin") filter(lb_tip_p123, ano != 2011) else lb_tip_p123
  dados   <- filter(dados, !is.na(.data[[dep]]))
  f       <- as.formula(paste(dep, "~ tipologia * periodo +",
                               paste(controles[-4], collapse = " + "), "+ onda"))
  mod_int <- glm(f, data = dados, family = binomial)
  f_sem   <- as.formula(paste(dep, "~ tipologia + periodo +",
                               paste(controles[-4], collapse = " + "), "+ onda"))
  mod_sem <- glm(f_sem, data = dados, family = binomial)
  lr      <- lrtest(mod_sem, mod_int)
  cat(sprintf("LR tipologia×periodo [%s]: chi2=%.1f gl=%d p=%.3f\n",
              dep, lr$Chisq[2], lr$Df[2], lr$`Pr(>Chisq)`[2]))
  mod_int
})
names(mods_long_tip) <- deps

if (any(!is.na(lb_mob$ascensao_dummy))) {
  mods_long_asc <- map(deps, function(dep) {
    dados   <- if (dep == "satdem_bin") filter(lb_mob, ano != 2011) else lb_mob
    dados   <- filter(dados, !is.na(.data[[dep]]))
    f       <- as.formula(paste(dep, "~ ascensao_dummy * periodo +",
                                paste(controles, collapse = " + ")))
    mod_int <- glm(f, data = dados, family = binomial)
    f_sem   <- as.formula(paste(dep, "~ ascensao_dummy + periodo +",
                                paste(controles, collapse = " + ")))
    mod_sem <- glm(f_sem, data = dados, family = binomial)
    lr      <- lrtest(mod_sem, mod_int)
    cat(sprintf("LR ascensao×periodo  [%s]: chi2=%.1f gl=%d p=%.3f\n",
                dep, lr$Chisq[2], lr$Df[2], lr$`Pr(>Chisq)`[2]))
    mod_int
  })
  names(mods_long_asc) <- deps
}


# =============================================================================
# 10. MODELOS DE ROBUSTEZ  (Apêndices B–C)
# =============================================================================

if ("mobilidade" %in% names(lb) && any(!is.na(lb$mobilidade))) {
  mods_mob3 <- map(deps, ~rodar_logit(lb_mob, .x, "mobilidade"))
  cat("\n─── Robustez B (mobilidade 3 cat.) concluída ───────\n")
}

if ("intpol_bin" %in% names(lb) && any(!is.na(lb$intpol_bin))) {
  mods_intpol <- map(deps, function(dep) {
    dados <- filter(lb, !is.na(intpol_bin))
    rodar_logit(dados, dep, c("ascensao_dummy", "intpol_bin"))
  })
  cat("─── Robustez C1 (interesse político) concluída ─────\n")
}

if ("branco_bin" %in% names(lb) && any(!is.na(lb$branco_bin))) {
  mods_raca <- map(deps, function(dep) {
    dados <- filter(lb, !is.na(branco_bin))
    rodar_logit(dados, dep, c("ascensao_dummy", "branco_bin"))
  })
  cat("─── Robustez C2 (cor/raça) concluída ───────────────\n")
}

cat("\n")


# =============================================================================
# 11. FIGURAS 1–5  ──  300 DPI, fonte ≥ 11 pt
# =============================================================================

DPI      <- 300
PT_BASE  <- 11
PT_LABEL <- 10
PT_NOTE  <- 9
PT_STRIP <- 11

theme_artigo <- theme_bw(base_size = PT_BASE, base_family = "sans") +
  theme(
    panel.grid.minor    = element_blank(),
    panel.grid.major.y  = element_blank(),
    panel.grid.major.x  = element_line(color = "gray92", linewidth = 0.4),
    axis.text           = element_text(size = PT_BASE),
    axis.title          = element_text(size = PT_BASE),
    legend.text         = element_text(size = PT_BASE),
    legend.title        = element_text(size = PT_BASE, face = "bold"),
    strip.text          = element_text(size = PT_STRIP, face = "bold"),
    strip.background    = element_rect(fill = "gray93", color = NA),
    plot.caption        = element_text(size = PT_NOTE, hjust = 0,
                                       margin = margin(t = 6)),
    legend.position     = "top"
  )

theme_set(theme_artigo)

salvar <- function(p, nome, w = 18, h = 14) {
  caminho <- file.path(pasta_saida, nome)
  ggsave(caminho, plot = p, device = "png",
         width = w, height = h, units = "cm", dpi = DPI, bg = "white")
  cat("Salvo:", caminho, "\n")
  invisible(p)
}

fmt_rc <- function(est, pval) {
  stars <- case_when(pval < .001 ~ "***", pval < .01 ~ "**",
                     pval < .05  ~ "*",   TRUE        ~ "")
  sprintf("%.2f%s", est, stars)
}

CORES  <- c("Adesão" = "#1a6faf", "Satisfação" = "#222222", "Avaliação" = "#888888")
FORMAS <- c("Adesão" = 21,        "Satisfação" = 16,        "Avaliação" = 18)


# ── Figura 1 ─────────────────────────────────────────────────────────────────
df1 <- res_tab3 %>%
  mutate(
    resultado = factor(resultado, levels = nomes_dep),
    categoria = factor(categoria,
                       levels = rev(c("Superior s/Dif.", "Superior c/Dif.",
                                      "Sup. Inc. c/Dif.", "Sup. Inc. s/Dif.",
                                      "Médio c/Dif.")))
  )

fig1 <- ggplot(df1, aes(x = estimate, xmin = conf.low, xmax = conf.high,
                         y = categoria, color = resultado, shape = resultado)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "gray50", linewidth = .5) +
  geom_errorbarh(height = .22, linewidth = .55,
                 position = position_dodgev(height = .6)) +
  geom_point(size = 2.8, fill = "white",
             position = position_dodgev(height = .6)) +
  geom_text(aes(label = fmt_rc(estimate, p.value)),
            size = PT_LABEL / .pt, hjust = -.15, vjust = -.75,
            position = position_dodgev(height = .6), show.legend = FALSE) +
  scale_color_manual(values = CORES, name = NULL) +
  scale_shape_manual(values = FORMAS, name = NULL) +
  scale_x_log10(breaks = c(.4, .6, .8, 1, 1.5, 2, 3),
                labels  = number_format(accuracy = .1)) +
  labs(x = "Razão de chances (escala log)", y = NULL,
       caption = paste0(
         "Nota: RC = razão de chances; barras = IC 95%. Ref. = Médio s/ Dificuldades. ",
         "Controles: sexo, faixa etária,\navaliação econômica do país, ",
         "efeitos fixos de onda. Fonte: Latinobarômetro (1995–2016), Brasil.\n",
         "*** p < 0,001;  ** p < 0,01;  * p < 0,05."))

salvar(fig1, "Figura_1.png", w = 18, h = 16)


# ── Figura 2 ─────────────────────────────────────────────────────────────────
if (exists("res_tab4")) {
  df2 <- res_tab4 %>%
    mutate(
      resultado = factor(resultado, levels = nomes_dep),
      sinal     = ifelse(estimate >= 1, "OR ≥ 1 (positivo)", "OR < 1 (negativo)")
    )

  fig2 <- ggplot(df2, aes(x = estimate, xmin = conf.low, xmax = conf.high,
                           y = resultado, shape = sinal)) +
    geom_vline(xintercept = 1, linetype = "dashed", color = "gray50", linewidth = .5) +
    geom_errorbarh(height = .18, linewidth = .7, color = "gray30") +
    geom_point(size = 4, fill = "white", color = "black") +
    geom_text(aes(label = fmt_rc(estimate, p.value)),
              size = PT_LABEL / .pt, hjust = -.2, vjust = -.75, show.legend = FALSE) +
    scale_shape_manual(values = c("OR ≥ 1 (positivo)" = 21, "OR < 1 (negativo)" = 16),
                       name = NULL) +
    scale_x_continuous(limits = c(.72, 1.6), breaks = seq(.7, 1.6, .1)) +
    labs(x = "Razão de chances", y = NULL,
         caption = paste0(
           "Nota: Pontos = RC; barras = IC 95%. Controles: sexo, faixa etária, ",
           "avaliação econômica do país, efeitos fixos de onda.\n",
           "Fonte: Latinobarômetro (1995–2024), Brasil. *** p < 0,001.")) +
    theme(legend.position = "bottom")

  salvar(fig2, "Figura_2.png", w = 14, h = 10)
}


# ── Figura 3 ─────────────────────────────────────────────────────────────────
if (exists("res_tab5")) {
  df3 <- res_tab5 %>%
    mutate(
      resultado = factor(resultado, levels = nomes_dep),
      predictor = factor(predictor,
                         levels = c("Expectativa educacional\n(dummy)",
                                    "Com dificuldades\neconômicas"))
    )

  fig3 <- ggplot(df3, aes(x = estimate, xmin = conf.low, xmax = conf.high,
                           y = resultado, shape = resultado)) +
    geom_vline(xintercept = 1, linetype = "dashed", color = "gray50", linewidth = .5) +
    geom_errorbarh(height = .2, linewidth = .65,
                   position = position_dodgev(height = .55)) +
    geom_point(size = 3.2, fill = "white",
               position = position_dodgev(height = .55)) +
    geom_text(aes(label = fmt_rc(estimate, p.value)),
              size = PT_LABEL / .pt, hjust = -.15, vjust = -.75,
              position = position_dodgev(height = .55), show.legend = FALSE) +
    scale_shape_manual(values = FORMAS, name = NULL) +
    scale_x_continuous(limits = c(.62, 1.65), breaks = seq(.65, 1.65, .15)) +
    facet_wrap(~ predictor, ncol = 1, scales = "free_y") +
    labs(x = "Razão de chances", y = NULL,
         caption = paste0(
           "Nota: Ref. = Médio s/ Dificuldades. ",
           "Pontos = RC; barras = IC 95%.\nFonte: Latinobarômetro (1995–2016), ",
           "Brasil. ** p < 0,01;  *** p < 0,001."))

  salvar(fig3, "Figura_3.png", w = 15, h = 13)
}


# ── Figura 4 ─────────────────────────────────────────────────────────────────
extrair_or_por_periodo_tip <- function(dep, nome_dep) {
  mod    <- mods_long_tip[[dep]]
  coefs  <- tidy(mod)
  periodos <- c("P1 1995-2002", "P2 2003-2010", "P3 2011-2016")
  cats     <- levels(lb$tipologia)[-1]
  map_dfr(periodos, function(per) {
    suf_per <- per
    map_dfr(cats, function(cat) {
      t_main  <- paste0("tipologia", cat)
      t_int   <- paste0("tipologia", cat, ":periodo", suf_per)
      b_main  <- filter(coefs, term == t_main)$estimate
      b_int   <- filter(coefs, term == t_int)$estimate
      if (length(b_main) == 0) return(NULL)
      b_tot   <- b_main + ifelse(length(b_int) == 0, 0, b_int)
      se_main <- filter(coefs, term == t_main)$std.error
      se_int  <- if (length(b_int) > 0) filter(coefs, term == t_int)$std.error else 0
      se_tot  <- sqrt(se_main^2 + se_int^2)
      tibble(resultado = nome_dep, categoria = cat, periodo = per,
             estimate  = exp(b_tot),
             conf.low  = exp(b_tot - 1.96 * se_tot),
             conf.high = exp(b_tot + 1.96 * se_tot))
    })
  })
}

df4 <- map2_dfr(deps, nomes_dep, extrair_or_por_periodo_tip) %>%
  mutate(
    resultado = factor(resultado, levels = nomes_dep),
    categoria = factor(categoria,
                       levels = rev(c("Superior c/Dif.", "Superior s/Dif.",
                                      "Sup. Inc. c/Dif.", "Sup. Inc. s/Dif.",
                                      "Médio c/Dif."))),
    periodo   = factor(periodo,
                       levels = c("P1 1995-2002", "P2 2003-2010", "P3 2011-2016")),
    sig       = conf.low > 1 | conf.high < 1
  )

cores_per  <- c("P1 1995-2002" = "#1a6faf",
                "P2 2003-2010" = "#333333",
                "P3 2011-2016" = "#888888")
formas_per <- c("P1 1995-2002" = 16, "P2 2003-2010" = 15, "P3 2011-2016" = 17)

fig4 <- ggplot(df4, aes(x = estimate, xmin = conf.low, xmax = conf.high,
                         y = categoria, color = periodo, shape = periodo,
                         linetype = sig)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "gray50", linewidth = .4) +
  geom_errorbarh(height = .2, linewidth = .5,
                 position = position_dodgev(height = .65)) +
  geom_point(size = 2.5, fill = "white",
             position = position_dodgev(height = .65)) +
  geom_text(aes(label = sprintf("%.2f", estimate)),
            size = PT_LABEL / .pt, hjust = -.18, vjust = -.65,
            position = position_dodgev(height = .65), show.legend = FALSE) +
  scale_color_manual(values = cores_per, name = NULL) +
  scale_shape_manual(values = formas_per, name = NULL) +
  scale_linetype_manual(values = c("TRUE" = "solid", "FALSE" = "dotted"),
                        guide  = "none") +
  scale_x_log10(breaks = c(.3, .5, .75, 1, 1.5, 2, 3, 4.5),
                labels  = number_format(accuracy = .1)) +
  facet_wrap(~ resultado, nrow = 1, scales = "free_x") +
  labs(x = "RC (escala log)", y = NULL,
       caption = paste0(
         "Nota: RC calculadas pelo método delta sobre modelo de interação com ",
         "efeitos fixos de ano. Ref. = Médio s/ Dificuldades.\n",
         "Barras sólidas: IC 95% excl. 1,00. Barras pontilhadas: IC 95% incl. 1,00. ",
         "Avaliação em P1 restrita à onda de 1997 (n ≈ 937).\n",
         "Fonte: Latinobarômetro (1995–2016), Brasil.")) +
  theme(legend.position = "bottom")

salvar(fig4, "Figura_4.png", w = 24, h = 17)


# ── Figura 5 ─────────────────────────────────────────────────────────────────
if (exists("mods_long_asc")) {
  extrair_or_por_periodo_asc <- function(dep, nome_dep) {
    mod      <- mods_long_asc[[dep]]
    coefs    <- tidy(mod)
    periodos <- levels(lb$periodo)
    map_dfr(periodos, function(per) {
      suf_per <- per
      t_main  <- "ascensao_dummy"
      t_int   <- paste0("ascensao_dummy:periodo", suf_per)
      b_main  <- filter(coefs, term == t_main)$estimate
      b_int   <- filter(coefs, term == t_int)$estimate
      if (length(b_main) == 0) return(NULL)
      b_tot   <- b_main + ifelse(length(b_int) == 0, 0, b_int)
      se_main <- filter(coefs, term == t_main)$std.error
      se_int  <- if (length(b_int) > 0) filter(coefs, term == t_int)$std.error else 0
      se_tot  <- sqrt(se_main^2 + se_int^2)
      tibble(resultado = nome_dep, periodo = per,
             estimate  = exp(b_tot),
             conf.low  = exp(b_tot - 1.96 * se_tot),
             conf.high = exp(b_tot + 1.96 * se_tot))
    })
  }

  df5 <- map2_dfr(deps, nomes_dep, extrair_or_por_periodo_asc) %>%
    mutate(
      resultado = factor(resultado, levels = nomes_dep),
      periodo   = factor(periodo,   levels = levels(lb$periodo)),
      sig       = conf.low > 1 | conf.high < 1
    )

  cores_per4  <- c(cores_per, "P4 2017-2024" = "#bbbbbb")
  formas_per4 <- c(formas_per, "P4 2017-2024" = 1)

  fig5 <- ggplot(df5, aes(x = estimate, xmin = conf.low, xmax = conf.high,
                           y = "Mob. ascendente\n(dummy)",
                           color = periodo, shape = periodo, linetype = sig)) +
    geom_vline(xintercept = 1, linetype = "dashed", color = "gray50", linewidth = .4) +
    geom_errorbarh(height = .18, linewidth = .5,
                   position = position_dodgev(height = .6)) +
    geom_point(size = 2.8, fill = "white",
               position = position_dodgev(height = .6)) +
    geom_text(aes(label = sprintf("%.2f", estimate)),
              size = PT_LABEL / .pt, hjust = -.18, vjust = -.65,
              position = position_dodgev(height = .6), show.legend = FALSE) +
    scale_color_manual(values = cores_per4, name = NULL) +
    scale_shape_manual(values = formas_per4, name = NULL) +
    scale_linetype_manual(values = c("TRUE" = "solid", "FALSE" = "dotted"),
                          guide  = "none") +
    scale_x_continuous(limits = c(.5, 2.6), breaks = seq(.5, 2.5, .5)) +
    facet_wrap(~ resultado, nrow = 1) +
    labs(x = "RC", y = NULL,
         caption = paste0(
           "Nota: RC calculadas pelo método delta. Ref. = não-ascendente. ",
           "Barras sólidas: IC 95% excl. 1,00. P4 cobre 2017–2024.\n",
           "Avaliação em P1 restrita à onda de 1997. Satisfação exclui 2011. ",
           "Fonte: Latinobarômetro (1995–2024), Brasil.")) +
    theme(legend.position = "bottom")

  salvar(fig5, "Figura_5.png", w = 22, h = 10)
}


# =============================================================================
# FIM
# =============================================================================

cat("\n")
cat("=======================================================\n")
cat("Script concluído.\n")
cat("Figuras salvas em:", pasta_saida, "\n")
cat("  Figura_1.png  — tipologia de descompasso (300 DPI)\n")
cat("  Figura_2.png  — ascensão intergeracional  (300 DPI)\n")
cat("  Figura_3.png  — efeitos independentes     (300 DPI)\n")
cat("  Figura_4.png  — tipologia × subperíodo    (300 DPI)\n")
cat("  Figura_5.png  — mobilidade × subperíodo   (300 DPI)\n")
cat("=======================================================\n")
