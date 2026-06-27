# -*- coding: UTF-8 -*-
# ============================================================
# RGPH4 - Etapa 3: Indicadores derivados preliminares
# Script 32: Preparar bases analíticas para indicadores
# Arquivo: 32_preparar_bases_analiticas_indicadores.R
# ============================================================
# Objetivo:
# - Carregar a configuração da Etapa 3 definida no script 31.
# - Inventariar os arquivos disponíveis na pasta de bases.
# - Identificar e ler automaticamente os módulos do RGPH4.
# - Padronizar chaves, variáveis geográficas e variáveis operacionais.
# - Preparar bases analíticas iniciais para os scripts 33 em diante.
# - Criar variáveis analíticas e de status para tratamento de não resposta,
#   não se aplica e valores inválidos.
# - Gerar saídas em RDS, CSV e HTML.
#
# Observação metodológica:
# As bases preparadas neste script são preliminares. Elas não incorporam edição
# final, imputação definitiva nem certificação oficial de resultados.
# ============================================================

options(
  stringsAsFactors = FALSE,
  scipen = 999,
  encoding = "UTF-8",
  warn = 1
)

inicio_script_32 <- Sys.time()

cat("============================================================\n")
cat("RGPH4 - Etapa 3: Script 32 - Preparar bases analíticas\n")
cat("Início:", format(inicio_script_32, "%Y-%m-%d %H:%M:%S"), "\n")
cat("============================================================\n\n")

# ============================================================
# 1. Carregar configuração do script 31, se necessário
# ============================================================

normalizar_caminho_local <- function(path) {
  normalizePath(path, winslash = "/", mustWork = FALSE)
}

localizar_script_31 <- function() {
  candidato_padrao <- "C:/Users/AI-TIC--03/Documents/Guine Buissau/Análise de dados/Scripts/scripts_indicadores_preliminares_rgph4/31_configuracao_indicadores_preliminares.R"

  candidatos <- unique(normalizar_caminho_local(c(
    file.path(getwd(), "31_configuracao_indicadores_preliminares.R"),
    file.path(dirname(getwd()), "31_configuracao_indicadores_preliminares.R"),
    candidato_padrao,
    file.path("C:/Users/AI-TIC--03/Documents/Guine Buissau/Análise de dados/Scripts/scripts_validacao_rgph4", "31_configuracao_indicadores_preliminares.R")
  )))

  encontrados <- candidatos[file.exists(candidatos)]
  if (length(encontrados) == 0) return(NA_character_)
  encontrados[1]
}

if (!exists("config_indicadores", inherits = TRUE)) {
  script_31 <- localizar_script_31()

  if (is.na(script_31) || length(script_31) == 0) {
    stop(
      "O objeto 'config_indicadores' não existe e o script 31 não foi encontrado. ",
      "Execute primeiro o script 31_configuracao_indicadores_preliminares.R ou coloque-o na mesma pasta do script 32.",
      call. = FALSE
    )
  }

  cat("Carregando configuração pelo script 31:\n", script_31, "\n\n")
  source(script_31, encoding = "UTF-8")
}

# Fallbacks mínimos, caso algum objeto/função não venha do script 31.
if (!exists("criar_pasta", inherits = TRUE)) {
  criar_pasta <- function(path) {
    path <- normalizar_caminho_local(path)
    if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
    path
  }
}

if (!exists("normalizar_caminho", inherits = TRUE)) {
  normalizar_caminho <- normalizar_caminho_local
}

if (!exists("pasta_raiz", inherits = TRUE)) {
  pasta_raiz <- normalizar_caminho_local(dirname(getwd()))
}

if (!exists("pasta_dicionarios", inherits = TRUE)) {
  pasta_dicionarios <- file.path(pasta_raiz, "Dicionários")
  if (!dir.exists(pasta_dicionarios)) pasta_dicionarios <- file.path(pasta_raiz, "Dicionarios")
}

if (!exists("pasta_bases", inherits = TRUE)) {
  pasta_bases <- file.path(pasta_raiz, "Bases", "Bases RGPH4")
}

if (!exists("pasta_saida_indicadores", inherits = TRUE)) {
  pasta_saida_indicadores <- file.path(pasta_raiz, "output_indicadores_preliminares_rgph4")
}

if (exists("DIR_DICIONARIOS", inherits = TRUE)) pasta_dicionarios <- DIR_DICIONARIOS
if (exists("DIR_BASES_RGPH4", inherits = TRUE)) pasta_bases <- DIR_BASES_RGPH4
if (exists("DIR_OUTPUT_INDICADORES", inherits = TRUE)) pasta_saida_indicadores <- DIR_OUTPUT_INDICADORES

if (!exists("pastas_indicadores", inherits = TRUE)) {
  pastas_indicadores <- list(
    raiz = criar_pasta(pasta_saida_indicadores),
    bases_analiticas = criar_pasta(file.path(pasta_saida_indicadores, "bases_analiticas")),
    relatorios = criar_pasta(file.path(pasta_saida_indicadores, "relatorios")),
    pipeline_execucao = criar_pasta(file.path(pasta_saida_indicadores, "pipeline_execucao"))
  )
}

if (!"bases_analiticas" %in% names(pastas_indicadores)) {
  pastas_indicadores$bases_analiticas <- criar_pasta(file.path(pasta_saida_indicadores, "bases_analiticas"))
}
if (!"relatorios" %in% names(pastas_indicadores)) {
  pastas_indicadores$relatorios <- criar_pasta(file.path(pasta_saida_indicadores, "relatorios"))
}
if (!"pipeline_execucao" %in% names(pastas_indicadores)) {
  pastas_indicadores$pipeline_execucao <- criar_pasta(file.path(pasta_saida_indicadores, "pipeline_execucao"))
}

pasta_scripts_indicadores_recomendada <- criar_pasta(
  file.path(pasta_raiz, "Scripts", "scripts_indicadores_preliminares_rgph4")
)

pasta_scripts_config_original <- if (exists("pasta_scripts", inherits = TRUE)) pasta_scripts else NA_character_
if (!exists("pasta_scripts", inherits = TRUE) || basename(pasta_scripts) != "scripts_indicadores_preliminares_rgph4") {
  pasta_scripts <- pasta_scripts_indicadores_recomendada
}

if (!exists("id_execucao_indicadores", inherits = TRUE) || is.na(id_execucao_indicadores) || !nzchar(id_execucao_indicadores)) {
  id_execucao_indicadores <- format(Sys.time(), "%Y%m%d_%H%M%S")
}

# ============================================================
# 2. Pacotes necessários
# ============================================================

pacotes_obrigatorios_32 <- c("dplyr", "readr", "stringr", "tidyr")
pacotes_ausentes_32 <- pacotes_obrigatorios_32[
  !vapply(pacotes_obrigatorios_32, requireNamespace, logical(1), quietly = TRUE)
]

if (length(pacotes_ausentes_32) > 0) {
  stop(
    "Pacotes obrigatórios ausentes para o script 32: ",
    paste(pacotes_ausentes_32, collapse = ", "),
    ". Instale com install.packages(c(",
    paste(sprintf('"%s"', pacotes_ausentes_32), collapse = ", "),
    ")).",
    call. = FALSE
  )
}

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(stringr)
  library(tidyr)
})

usar_readxl <- requireNamespace("readxl", quietly = TRUE)

# ============================================================
# 3. Funções auxiliares específicas do script 32
# ============================================================

remover_acentos <- function(x) {
  x <- as.character(x)
  y <- suppressWarnings(iconv(x, from = "", to = "ASCII//TRANSLIT"))
  y[is.na(y)] <- x[is.na(y)]
  y
}

normalizar_texto_busca <- function(x) {
  x <- remover_acentos(x)
  x <- tolower(x)
  x <- gsub("[^a-z0-9]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)
  x
}

limpar_nomes_colunas <- function(df) {
  nomes_originais <- names(df)
  nomes <- remover_acentos(nomes_originais)
  nomes <- trimws(nomes)
  nomes <- gsub("[[:space:]]+", "_", nomes)
  nomes <- gsub("[^A-Za-z0-9_]", "_", nomes)
  nomes <- gsub("_+", "_", nomes)
  nomes <- gsub("^_|_$", "", nomes)
  nomes <- toupper(nomes)
  nomes[nomes == ""] <- paste0("VAR_", which(nomes == ""))
  names(df) <- make.unique(nomes, sep = "_")
  attr(df, "nomes_originais") <- nomes_originais
  df
}

valor_vazio <- function(x) {
  is.na(x) | trimws(as.character(x)) == ""
}

if (!exists("como_numero", inherits = TRUE)) {
  como_numero <- function(x) {
    if (is.numeric(x)) return(x)
    x <- as.character(x)
    x <- trimws(x)
    x <- gsub("[[:space:]]+", "", x)
    x <- gsub(",", ".", x, fixed = TRUE)
    suppressWarnings(as.numeric(x))
  }
}

if (!exists("esc_html", inherits = TRUE)) {
  esc_html <- function(x) {
    x <- as.character(x)
    x[is.na(x)] <- ""
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    x <- gsub(">", "&gt;", x, fixed = TRUE)
    x <- gsub('"', "&quot;", x, fixed = TRUE)
    x
  }
}

if (!exists("criar_tabela_html", inherits = TRUE)) {
  criar_tabela_html <- function(df, max_linhas = 300) {
    if (is.null(df) || nrow(df) == 0) return("<p><em>Sem registros.</em></p>")
    df <- as.data.frame(df, stringsAsFactors = FALSE)
    if (!is.null(max_linhas) && is.finite(max_linhas) && nrow(df) > max_linhas) {
      df <- utils::head(df, max_linhas)
    }
    cab <- paste0("<th>", esc_html(names(df)), "</th>", collapse = "")
    linhas <- apply(df, 1, function(r) paste0("<tr>", paste0("<td>", esc_html(r), "</td>", collapse = ""), "</tr>"))
    paste0("<table><thead><tr>", cab, "</tr></thead><tbody>", paste(linhas, collapse = "\n"), "</tbody></table>")
  }
}

if (!exists("salvar_csv_seguro", inherits = TRUE)) {
  salvar_csv_seguro <- function(df, arquivo, na = "") {
    criar_pasta(dirname(arquivo))
    if (requireNamespace("readr", quietly = TRUE)) {
      readr::write_csv(df, arquivo, na = na)
    } else {
      utils::write.csv(df, arquivo, row.names = FALSE, na = na, fileEncoding = "UTF-8")
    }
    invisible(arquivo)
  }
}

if (!exists("salvar_rds_seguro", inherits = TRUE)) {
  salvar_rds_seguro <- function(obj, arquivo) {
    criar_pasta(dirname(arquivo))
    saveRDS(obj, arquivo)
    invisible(arquivo)
  }
}

if (!exists("gerar_html_simples", inherits = TRUE)) {
  gerar_html_simples <- function(titulo, corpo_html, arquivo) {
    criar_pasta(dirname(arquivo))
    html <- paste0(
      "<!DOCTYPE html><html lang='pt'><head><meta charset='UTF-8'><title>", esc_html(titulo), "</title>",
      "<style>body{font-family:Arial,Helvetica,sans-serif;margin:28px;color:#222;}h1{color:#17365d;}h2{color:#17365d;border-bottom:1px solid #ddd;padding-bottom:4px;}table{border-collapse:collapse;width:100%;font-size:12px;}th{background:#17365d;color:white;text-align:left;padding:6px;border:1px solid #ccc;}td{padding:5px;border:1px solid #ccc;vertical-align:top;}tr:nth-child(even){background:#f7f7f7}.nota{background:#fff8dc;border-left:5px solid #e0a800;padding:10px;margin:12px 0}.ok{color:#146c2e;font-weight:bold}.falha{color:#a00000;font-weight:bold}.mono{font-family:Consolas,monospace}.rodape{font-size:12px;color:#666;margin-top:28px;border-top:1px solid #ddd;padding-top:10px;}</style>",
      "</head><body>", corpo_html, "</body></html>"
    )
    writeLines(html, arquivo, useBytes = TRUE)
    invisible(arquivo)
  }
}

coalesce_colunas_32 <- function(df, candidatas, padrao = NA_character_) {
  candidatas <- candidatas[candidatas %in% names(df)]
  if (length(candidatas) == 0) return(rep(padrao, nrow(df)))
  x <- as.character(df[[candidatas[1]]])
  if (length(candidatas) > 1) {
    for (col in candidatas[-1]) {
      vazio <- valor_vazio(x)
      x[vazio] <- as.character(df[[col]][vazio])
    }
  }
  x[valor_vazio(x)] <- NA_character_
  x
}

coalesce_numero_32 <- function(df, candidatas) {
  como_numero(coalesce_colunas_32(df, candidatas, padrao = NA_character_))
}

padronizar_texto_codigo <- function(x, largura = NULL) {
  x <- as.character(x)
  x <- trimws(x)
  x[x == "" | is.na(x)] <- NA_character_
  if (!is.null(largura)) {
    x <- ifelse(
      is.na(x),
      NA_character_,
      ifelse(nchar(x) < largura, stringr::str_pad(x, width = largura, side = "left", pad = "0"), x)
    )
  }
  x
}

resolver_colunas_presentes <- function(df, candidatas) {
  candidatas[candidatas %in% names(df)]
}

primeira_coluna_presente <- function(df, candidatas) {
  candidatas <- resolver_colunas_presentes(df, candidatas)
  if (length(candidatas) == 0) return(NA_character_)
  candidatas[1]
}

obter_metadados_arquivo <- function(arquivo) {
  info <- file.info(arquivo)
  data.frame(
    arquivo = normalizar_caminho(arquivo),
    nome_arquivo = basename(arquivo),
    pasta = dirname(normalizar_caminho(arquivo)),
    extensao = tolower(tools::file_ext(arquivo)),
    tamanho_bytes = as.numeric(info$size),
    modificado_em = as.character(info$mtime),
    stringsAsFactors = FALSE
  )
}

contar_nao_vazios <- function(x) sum(!valor_vazio(x))
contar_duplicados_nao_vazios <- function(x) {
  x <- as.character(x)
  x <- x[!valor_vazio(x)]
  sum(duplicated(x))
}

# ============================================================
# 3.1. Tratamento analítico de não resposta, não se aplica e inválidos
# ============================================================

if (!exists("codigos_especiais_analiticos", inherits = TRUE)) {
  codigos_especiais_analiticos <- list(
    categoricas = list(
      nao_resposta_um_digito = "9",
      nao_resposta_dois_digitos = "99",
      nao_resposta_tres_digitos = "999",
      nao_resposta_quatro_digitos = "9999",
      nao_se_aplica = NA_character_,
      valor_invalido = NA_character_,
      status_valor_valido = "Valor válido",
      status_nao_resposta = "Não resposta",
      status_nao_se_aplica = "Não se aplica",
      status_valor_invalido = "Valor inválido transformado em branco",
      status_indefinido = "Indefinido"
    ),
    quantitativas = list(
      nao_resposta = -1,
      nao_calculado = -1,
      nao_se_aplica = NA_real_,
      valor_invalido = NA_real_,
      status_valor_valido = "Valor válido",
      status_nao_resposta = "Não resposta / não calculado",
      status_nao_se_aplica = "Não se aplica",
      status_valor_invalido = "Valor inválido transformado em branco",
      status_indefinido = "Indefinido"
    )
  )
}

if (!exists("codigos_especiais_analiticos_df", inherits = TRUE)) {
  codigos_especiais_analiticos_df <- data.frame(
    tipo_variavel = c("Categórica", "Categórica", "Categórica", "Categórica", "Quantitativa", "Quantitativa"),
    situacao = c("Valor válido", "Não resposta", "Não se aplica", "Valor inválido", "Não resposta / não calculado", "Não se aplica"),
    valor_analitico = c("Mantém código original válido", "9/99/999/9999", "Branco/NA", "Branco/NA", "-1", "Branco/NA_real_"),
    status_preenchimento = c("Valor válido", "Não resposta", "Não se aplica", "Valor inválido transformado em branco", "Não resposta / não calculado", "Não se aplica"),
    observacao = c(
      "Valor presente no dicionário SAR.",
      "Vazio em pergunta aplicável; código calculado conforme número de dígitos da variável.",
      "Pergunta fora do universo; permanece branco/NA.",
      "Valor não previsto; variável analítica fica branco/NA e status preserva ocorrência.",
      "Vazio ou impossibilidade de cálculo em pergunta aplicável.",
      "Pergunta fora do universo; permanece branco/NA_real_."
    ),
    stringsAsFactors = FALSE
  )
}

obter_codigo_nao_resposta_categorica_32 <- function(valores_validos, minimo_digitos = 1) {
  valores_validos <- as.character(valores_validos)
  valores_validos <- trimws(valores_validos)
  valores_validos <- valores_validos[!is.na(valores_validos) & valores_validos != ""]
  n_digitos <- if (length(valores_validos) == 0) minimo_digitos else max(nchar(valores_validos), na.rm = TRUE)
  n_digitos <- max(n_digitos, minimo_digitos)
  paste(rep("9", n_digitos), collapse = "")
}

interpretar_aplica_32 <- function(x) {
  y <- normalizar_texto_busca(as.character(x))
  dplyr::case_when(
    y %in% c("1", "sim", "s", "true", "verdadeiro", "aplica", "yes", "y") ~ TRUE,
    y %in% c("0", "2", "nao", "n", "false", "falso", "nao_aplica", "nao_se_aplica", "no") ~ FALSE,
    is.na(y) | y == "" ~ TRUE,
    TRUE ~ TRUE
  )
}

obter_flag_aplica_32 <- function(df, var) {
  candidatos <- c(paste0("APLICA_", var), paste0(var, "_APLICA"), paste0("UNIVERSO_", var))
  col <- primeira_coluna_presente(df, candidatos)
  if (is.na(col)) return(rep(TRUE, nrow(df)))
  interpretar_aplica_32(df[[col]])
}

classificar_preenchimento_categorico_32 <- function(valor, aplica, valores_validos) {
  valor_chr <- as.character(valor)
  valor_chr <- trimws(valor_chr)
  valor_chr[is.na(valor_chr) | valor_chr == ""] <- NA_character_
  valores_validos <- as.character(valores_validos)
  valores_validos <- trimws(valores_validos)
  dplyr::case_when(
    !aplica ~ codigos_especiais_analiticos$categoricas$status_nao_se_aplica,
    aplica & is.na(valor_chr) ~ codigos_especiais_analiticos$categoricas$status_nao_resposta,
    aplica & valor_chr %in% valores_validos ~ codigos_especiais_analiticos$categoricas$status_valor_valido,
    aplica & !valor_chr %in% valores_validos ~ codigos_especiais_analiticos$categoricas$status_valor_invalido,
    TRUE ~ codigos_especiais_analiticos$categoricas$status_indefinido
  )
}

criar_variavel_categorica_analitica_32 <- function(valor, aplica, valores_validos) {
  valor_chr <- as.character(valor)
  valor_chr <- trimws(valor_chr)
  valor_chr[is.na(valor_chr) | valor_chr == ""] <- NA_character_
  status <- classificar_preenchimento_categorico_32(valor_chr, aplica, valores_validos)
  cod_nao_resposta <- obter_codigo_nao_resposta_categorica_32(valores_validos)
  dplyr::case_when(
    status == codigos_especiais_analiticos$categoricas$status_valor_valido ~ valor_chr,
    status == codigos_especiais_analiticos$categoricas$status_nao_resposta ~ cod_nao_resposta,
    status == codigos_especiais_analiticos$categoricas$status_nao_se_aplica ~ NA_character_,
    status == codigos_especiais_analiticos$categoricas$status_valor_invalido ~ NA_character_,
    TRUE ~ NA_character_
  )
}

classificar_preenchimento_quantitativo_32 <- function(valor, aplica, minimo = -Inf, maximo = Inf) {
  valor_num <- como_numero(valor)
  dplyr::case_when(
    !aplica ~ codigos_especiais_analiticos$quantitativas$status_nao_se_aplica,
    aplica & is.na(valor_num) ~ codigos_especiais_analiticos$quantitativas$status_nao_resposta,
    aplica & !is.na(valor_num) & valor_num >= minimo & valor_num <= maximo ~ codigos_especiais_analiticos$quantitativas$status_valor_valido,
    aplica & !is.na(valor_num) & (valor_num < minimo | valor_num > maximo) ~ codigos_especiais_analiticos$quantitativas$status_valor_invalido,
    TRUE ~ codigos_especiais_analiticos$quantitativas$status_indefinido
  )
}

criar_variavel_quantitativa_analitica_32 <- function(valor, aplica, minimo = -Inf, maximo = Inf) {
  valor_num <- como_numero(valor)
  status <- classificar_preenchimento_quantitativo_32(valor_num, aplica, minimo, maximo)
  dplyr::case_when(
    status == codigos_especiais_analiticos$quantitativas$status_valor_valido ~ valor_num,
    status == codigos_especiais_analiticos$quantitativas$status_nao_resposta ~ codigos_especiais_analiticos$quantitativas$nao_resposta,
    status == codigos_especiais_analiticos$quantitativas$status_nao_se_aplica ~ NA_real_,
    status == codigos_especiais_analiticos$quantitativas$status_valor_invalido ~ NA_real_,
    TRUE ~ NA_real_
  )
}

# ============================================================
# 3.2. Leitura do dicionário SAR para valores válidos
# ============================================================

padronizar_dicionario_sar_32 <- function(df, aba = NA_character_) {
  if (is.null(df) || nrow(df) == 0) return(data.frame())
  names(df) <- normalizar_texto_busca(names(df))
  obter <- function(candidatas) {
    candidatas <- normalizar_texto_busca(candidatas)
    col <- candidatas[candidatas %in% names(df)][1]
    if (is.na(col) || length(col) == 0) return(rep(NA_character_, nrow(df)))
    as.character(df[[col]])
  }
  out <- data.frame(
    aba = aba,
    modulo = obter(c("modulo", "módulo", "module")),
    variavel = obter(c("variavel", "variável", "variable", "nome_variavel")),
    descricao = obter(c("descricao", "descrição", "pergunta", "label")),
    tipo = obter(c("tipo", "type")),
    valor = obter(c("valor", "codigo", "código", "code", "categoria")),
    designacao = obter(c("designacao", "designação", "rotulo", "rótulo", "label_categoria", "descricao_categoria", "descrição_categoria")),
    stringsAsFactors = FALSE
  )
  out[] <- lapply(out, function(x) {
    x <- as.character(x)
    x <- trimws(x)
    x[x == "" | is.na(x)] <- NA_character_
    x
  })
  out <- out[!is.na(out$variavel) & out$variavel != "", , drop = FALSE]
  out
}

ler_dicionario_sar_32 <- function(arquivo) {
  if (!file.exists(arquivo) || !usar_readxl) return(data.frame())
  abas <- tryCatch(readxl::excel_sheets(arquivo), error = function(e) character())
  if (length(abas) == 0) return(data.frame())
  lista <- lapply(abas, function(aba) {
    df <- tryCatch(
      suppressMessages(readxl::read_excel(arquivo, sheet = aba, col_types = "text")),
      error = function(e) NULL
    )
    padronizar_dicionario_sar_32(df, aba = aba)
  })
  dplyr::bind_rows(lista) |>
    dplyr::filter(!is.na(.data$variavel), .data$variavel != "") |>
    dplyr::distinct(.data$variavel, .data$valor, .data$designacao, .keep_all = TRUE)
}

arquivo_dicionario_sar_32 <- if (exists("arquivo_dicionario_sar", inherits = TRUE)) {
  arquivo_dicionario_sar
} else {
  file.path(pasta_dicionarios, "SAR RGPH.xlsx")
}

dicionario_sar_32 <- ler_dicionario_sar_32(arquivo_dicionario_sar_32)

if (nrow(dicionario_sar_32) == 0) {
  warning(
    "Dicionário SAR não encontrado ou não pôde ser lido pelo script 32. ",
    "O tratamento analítico automático das variáveis categóricas ficará limitado.",
    call. = FALSE
  )
}

obter_valores_validos_dicionario_32 <- function(var) {
  if (nrow(dicionario_sar_32) == 0) return(character())
  valores <- dicionario_sar_32$valor[dicionario_sar_32$variavel == var]
  valores <- as.character(valores)
  valores <- trimws(valores)
  valores <- valores[!is.na(valores) & valores != ""]
  unique(valores)
}

identificar_variaveis_categoricas_dicionario_32 <- function(df) {
  if (nrow(dicionario_sar_32) == 0) return(character())
  vars_dic <- dicionario_sar_32 |>
    dplyr::filter(!is.na(.data$valor), trimws(.data$valor) != "") |>
    dplyr::pull(.data$variavel) |>
    unique()
  vars_dic[vars_dic %in% names(df)]
}

aplicar_tratamento_analitico_categoricas_32 <- function(df, modulo) {
  if (is.null(df) || nrow(df) == 0) return(list(base = df, diagnostico = data.frame()))
  vars <- identificar_variaveis_categoricas_dicionario_32(df)
  vars <- vars[!grepl("_PAD$|_ANALITICA$|_STATUS$|^APLICA_|_APLICA$|^CTX_", vars, ignore.case = TRUE)]
  diagnosticos <- list()
  for (var in vars) {
    valores_validos <- obter_valores_validos_dicionario_32(var)
    if (length(valores_validos) == 0) next
    aplica <- obter_flag_aplica_32(df, var)
    status <- classificar_preenchimento_categorico_32(df[[var]], aplica, valores_validos)
    analitica <- criar_variavel_categorica_analitica_32(df[[var]], aplica, valores_validos)
    var_status <- paste0(var, "_STATUS")
    var_analitica <- paste0(var, "_ANALITICA")
    df[[var_status]] <- status
    df[[var_analitica]] <- analitica
    diagnosticos[[var]] <- data.frame(
      modulo = modulo,
      variavel = var,
      variavel_status = var_status,
      variavel_analitica = var_analitica,
      registros = nrow(df),
      aplica = sum(aplica, na.rm = TRUE),
      nao_se_aplica = sum(!aplica, na.rm = TRUE),
      valor_valido = sum(status == codigos_especiais_analiticos$categoricas$status_valor_valido, na.rm = TRUE),
      nao_resposta = sum(status == codigos_especiais_analiticos$categoricas$status_nao_resposta, na.rm = TRUE),
      valor_invalido_transformado_branco = sum(status == codigos_especiais_analiticos$categoricas$status_valor_invalido, na.rm = TRUE),
      codigo_nao_resposta = obter_codigo_nao_resposta_categorica_32(valores_validos),
      qtd_valores_validos_dicionario = length(valores_validos),
      stringsAsFactors = FALSE
    )
  }
  list(base = df, diagnostico = dplyr::bind_rows(diagnosticos))
}

aplicar_tratamento_analitico_quantitativas_chave_32 <- function(df, modulo) {
  if (is.null(df) || nrow(df) == 0) return(list(base = df, diagnostico = data.frame()))
  diagnosticos <- list()
  if (modulo == "individuo" && "IDADE_BASE_PAD" %in% names(df)) {
    var <- "IDADE_BASE_PAD"
    aplica <- rep(TRUE, nrow(df))
    status <- classificar_preenchimento_quantitativo_32(df[[var]], aplica, minimo = 0, maximo = 130)
    analitica <- criar_variavel_quantitativa_analitica_32(df[[var]], aplica, minimo = 0, maximo = 130)
    df$IDADE_STATUS <- status
    df$IDADE_ANALITICA <- analitica
    diagnosticos[[var]] <- data.frame(
      modulo = modulo,
      variavel = var,
      variavel_status = "IDADE_STATUS",
      variavel_analitica = "IDADE_ANALITICA",
      registros = nrow(df),
      aplica = sum(aplica, na.rm = TRUE),
      nao_se_aplica = sum(!aplica, na.rm = TRUE),
      valor_valido = sum(status == codigos_especiais_analiticos$quantitativas$status_valor_valido, na.rm = TRUE),
      nao_resposta = sum(status == codigos_especiais_analiticos$quantitativas$status_nao_resposta, na.rm = TRUE),
      valor_invalido_transformado_branco = sum(status == codigos_especiais_analiticos$quantitativas$status_valor_invalido, na.rm = TRUE),
      codigo_nao_resposta = as.character(codigos_especiais_analiticos$quantitativas$nao_resposta),
      qtd_valores_validos_dicionario = NA_integer_,
      stringsAsFactors = FALSE
    )
  }
  list(base = df, diagnostico = dplyr::bind_rows(diagnosticos))
}

aplicar_tratamento_analitico_modulo_32 <- function(df, modulo) {
  r1 <- aplicar_tratamento_analitico_categoricas_32(df, modulo)
  r2 <- aplicar_tratamento_analitico_quantitativas_chave_32(r1$base, modulo)
  list(base = r2$base, diagnostico = dplyr::bind_rows(r1$diagnostico, r2$diagnostico))
}

# ============================================================
# 4. Inventário de arquivos da pasta de bases
# ============================================================

extensoes_suportadas <- c("rds", "csv", "txt", "tsv", "xlsx", "xls")

if (!dir.exists(pasta_bases)) {
  stop("A pasta de bases não existe: ", pasta_bases, call. = FALSE)
}

arquivos_bases <- list.files(
  pasta_bases,
  recursive = TRUE,
  full.names = TRUE,
  all.files = FALSE
)

arquivos_bases <- arquivos_bases[file.info(arquivos_bases)$isdir == FALSE]
arquivos_bases <- arquivos_bases[tolower(tools::file_ext(arquivos_bases)) %in% extensoes_suportadas]

inventario_arquivos_bases <- if (length(arquivos_bases) > 0) {
  dplyr::bind_rows(lapply(arquivos_bases, obter_metadados_arquivo))
} else {
  data.frame(
    arquivo = character(), nome_arquivo = character(), pasta = character(), extensao = character(),
    tamanho_bytes = numeric(), modificado_em = character(), stringsAsFactors = FALSE
  )
}

if (nrow(inventario_arquivos_bases) == 0) {
  warning("Nenhum arquivo de base foi encontrado em: ", pasta_bases, call. = FALSE)
}

arquivo_inventario <- file.path(
  pastas_indicadores$bases_analiticas,
  paste0("inventario_arquivos_bases_indicadores_", id_execucao_indicadores, ".csv")
)
salvar_csv_seguro(inventario_arquivos_bases, arquivo_inventario)

# ============================================================
# 5. Definição dos módulos e padrões de busca
# ============================================================

modulos_rgph4 <- list(
  edificio = list(
    nome = "Edifício",
    padroes = c("edificio", "edif", "eda", "building"),
    id_principal = c("EDA000", "ID_EDIFICIO", "EDIFICIO_ID"),
    id_pai = character()
  ),
  alojamento = list(
    nome = "Alojamento",
    padroes = c("alojamento", "aloj", "ala", "housing", "unidade_habitacional"),
    id_principal = c("ALA000", "ID_ALOJAMENTO", "ALOJAMENTO_ID"),
    id_pai = c("EDA000", "ID_EDIFICIO", "EDIFICIO_ID")
  ),
  agregado = list(
    nome = "Agregado familiar",
    padroes = c("agregado", "familia", "afa", "agreg", "household"),
    id_principal = c("AFA000", "ID_AGREGADO", "AGREGADO_ID"),
    id_pai = c("ALA000", "ID_ALOJAMENTO", "ALOJAMENTO_ID")
  ),
  individuo = list(
    nome = "Indivíduo",
    padroes = c("individuo", "indiv", "pessoa", "ina", "individual", "person"),
    id_principal = c("INA000", "ID_INDIVIDUO", "INDIVIDUO_ID", "PESSOA_ID"),
    id_pai = c("AFA000", "ID_AGREGADO", "AGREGADO_ID")
  ),
  emigracao = list(
    nome = "Emigração internacional",
    padroes = c("emigracao", "emigrante", "emig", "emi", "eia", "migration"),
    id_principal = c("EMA000", "EIA000", "EMI000", "EMG000", "ID_EMIGRANTE", "ID_EMIGRACAO"),
    id_pai = c("AFA000", "ID_AGREGADO", "AGREGADO_ID")
  ),
  mortalidade = list(
    nome = "Mortalidade no agregado",
    padroes = c("mortalidade", "mortal", "obito", "obitos", "moa", "death"),
    id_principal = c("MOA000", "MOR000", "MTA000", "ID_OBITO", "ID_MORTALIDADE"),
    id_pai = c("AFA000", "ID_AGREGADO", "AGREGADO_ID")
  )
)

pontuar_arquivo_modulo <- function(arquivo, padroes) {
  texto <- normalizar_texto_busca(paste(basename(arquivo), dirname(arquivo), sep = " "))
  padroes <- normalizar_texto_busca(padroes)
  pontos <- 0
  for (p in padroes) {
    if (grepl(paste0("(^|_)", p, "($|_)"), texto)) pontos <- pontos + 10
    if (grepl(p, texto, fixed = TRUE)) pontos <- pontos + 3
  }
  if (grepl("relatorio|resumo|log|falha|dashboard|plausibilidade|validacao", texto)) pontos <- pontos - 8
  pontos
}

pontuar_aba_modulo <- function(nome_aba, padroes) {
  texto <- normalizar_texto_busca(nome_aba)
  padroes <- normalizar_texto_busca(padroes)
  pontos <- 0
  for (p in padroes) {
    if (grepl(paste0("(^|_)", p, "($|_)"), texto)) pontos <- pontos + 10
    if (grepl(p, texto, fixed = TRUE)) pontos <- pontos + 3
  }
  pontos
}

# ============================================================
# 6. Leitura robusta de arquivos
# ============================================================

ler_csv_robusto <- function(arquivo) {
  delimitadores <- c(",", ";", "\t", "|")
  tentativas <- lapply(delimitadores, function(delim) {
    tryCatch(
      readr::read_delim(
        file = arquivo,
        delim = delim,
        locale = readr::locale(encoding = "UTF-8"),
        show_col_types = FALSE,
        progress = FALSE,
        guess_max = 10000,
        trim_ws = TRUE
      ),
      error = function(e) NULL
    )
  })
  ncols <- vapply(tentativas, function(x) if (is.null(x)) 0 else ncol(x), numeric(1))
  nlins <- vapply(tentativas, function(x) if (is.null(x)) 0 else nrow(x), numeric(1))
  if (max(ncols) == 0) stop("Não foi possível ler o arquivo delimitado: ", arquivo, call. = FALSE)
  escolhido <- order(ncols, nlins, decreasing = TRUE)[1]
  as.data.frame(tentativas[[escolhido]], stringsAsFactors = FALSE)
}

ler_excel_robusto <- function(arquivo, aba = NULL) {
  if (!usar_readxl) {
    stop("O pacote 'readxl' é necessário para ler Excel. Instale com install.packages('readxl'). Arquivo: ", arquivo, call. = FALSE)
  }
  if (is.null(aba) || is.na(aba) || !nzchar(aba)) {
    abas <- readxl::excel_sheets(arquivo)
    aba <- abas[1]
  }
  as.data.frame(readxl::read_excel(arquivo, sheet = aba, guess_max = 10000), stringsAsFactors = FALSE)
}

ler_base_arquivo <- function(arquivo, aba = NULL) {
  extensao <- tolower(tools::file_ext(arquivo))
  df <- switch(
    extensao,
    "rds" = readRDS(arquivo),
    "csv" = ler_csv_robusto(arquivo),
    "txt" = ler_csv_robusto(arquivo),
    "tsv" = readr::read_tsv(arquivo, show_col_types = FALSE, progress = FALSE),
    "xlsx" = ler_excel_robusto(arquivo, aba),
    "xls" = ler_excel_robusto(arquivo, aba),
    stop("Extensão não suportada: ", extensao, call. = FALSE)
  )
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  limpar_nomes_colunas(df)
}

# ============================================================
# 7. Seleção automática das bases dos módulos
# ============================================================

selecionar_fonte_modulo <- function(modulo, info_modulo) {
  if (length(arquivos_bases) == 0) {
    return(list(tipo = "nao_encontrado", arquivo = NA_character_, aba = NA_character_, pontuacao = 0))
  }
  pontuacoes <- vapply(arquivos_bases, pontuar_arquivo_modulo, numeric(1), padroes = info_modulo$padroes)
  if (max(pontuacoes, na.rm = TRUE) > 0) {
    candidatos <- data.frame(
      arquivo = arquivos_bases,
      pontuacao = pontuacoes,
      modificado_em = as.POSIXct(file.info(arquivos_bases)$mtime),
      stringsAsFactors = FALSE
    ) |>
      dplyr::filter(.data$pontuacao == max(.data$pontuacao, na.rm = TRUE)) |>
      dplyr::arrange(dplyr::desc(.data$modificado_em))
    return(list(tipo = "arquivo", arquivo = normalizar_caminho(candidatos$arquivo[1]), aba = NA_character_, pontuacao = candidatos$pontuacao[1]))
  }
  arquivos_excel <- arquivos_bases[tolower(tools::file_ext(arquivos_bases)) %in% c("xlsx", "xls")]
  if (length(arquivos_excel) > 0 && usar_readxl) {
    candidatos_abas <- list()
    for (arq in arquivos_excel) {
      abas <- tryCatch(readxl::excel_sheets(arq), error = function(e) character())
      if (length(abas) == 0) next
      pont_abas <- vapply(abas, pontuar_aba_modulo, numeric(1), padroes = info_modulo$padroes)
      if (max(pont_abas, na.rm = TRUE) > 0) {
        candidatos_abas[[length(candidatos_abas) + 1]] <- data.frame(
          arquivo = arq,
          aba = abas[which.max(pont_abas)],
          pontuacao = max(pont_abas, na.rm = TRUE),
          modificado_em = as.POSIXct(file.info(arq)$mtime),
          stringsAsFactors = FALSE
        )
      }
    }
    if (length(candidatos_abas) > 0) {
      cand <- dplyr::bind_rows(candidatos_abas) |>
        dplyr::arrange(dplyr::desc(.data$pontuacao), dplyr::desc(.data$modificado_em))
      return(list(tipo = "aba_excel", arquivo = normalizar_caminho(cand$arquivo[1]), aba = cand$aba[1], pontuacao = cand$pontuacao[1]))
    }
  }
  list(tipo = "nao_encontrado", arquivo = NA_character_, aba = NA_character_, pontuacao = 0)
}

fontes_modulos <- lapply(names(modulos_rgph4), function(modulo) {
  fonte <- selecionar_fonte_modulo(modulo, modulos_rgph4[[modulo]])
  data.frame(
    modulo = modulo,
    nome_modulo = modulos_rgph4[[modulo]]$nome,
    tipo_fonte = fonte$tipo,
    arquivo = fonte$arquivo,
    aba = fonte$aba,
    pontuacao = fonte$pontuacao,
    stringsAsFactors = FALSE
  )
}) |>
  dplyr::bind_rows()

arquivo_selecao <- file.path(
  pastas_indicadores$bases_analiticas,
  paste0("selecao_bases_modulos_indicadores_", id_execucao_indicadores, ".csv")
)
salvar_csv_seguro(fontes_modulos, arquivo_selecao)

# ============================================================
# 8. Leitura das bases selecionadas
# ============================================================

bases_brutas_modulos <- list()
status_leitura_modulos <- list()

for (modulo in names(modulos_rgph4)) {
  fonte <- fontes_modulos |>
    dplyr::filter(.data$modulo == !!modulo)
  if (nrow(fonte) == 0 || fonte$tipo_fonte[1] == "nao_encontrado" || is.na(fonte$arquivo[1])) {
    bases_brutas_modulos[[modulo]] <- data.frame()
    status_leitura_modulos[[modulo]] <- data.frame(
      modulo = modulo,
      nome_modulo = modulos_rgph4[[modulo]]$nome,
      status = "não encontrado",
      arquivo = NA_character_,
      aba = NA_character_,
      linhas = 0,
      colunas = 0,
      erro = NA_character_,
      stringsAsFactors = FALSE
    )
    next
  }
  cat("Lendo módulo ", modulo, ": ", fonte$arquivo[1], "\n", sep = "")
  leitura <- tryCatch(ler_base_arquivo(fonte$arquivo[1], fonte$aba[1]), error = function(e) e)
  if (inherits(leitura, "error")) {
    bases_brutas_modulos[[modulo]] <- data.frame()
    status_leitura_modulos[[modulo]] <- data.frame(
      modulo = modulo,
      nome_modulo = modulos_rgph4[[modulo]]$nome,
      status = "erro de leitura",
      arquivo = fonte$arquivo[1],
      aba = fonte$aba[1],
      linhas = 0,
      colunas = 0,
      erro = conditionMessage(leitura),
      stringsAsFactors = FALSE
    )
  } else {
    bases_brutas_modulos[[modulo]] <- leitura
    status_leitura_modulos[[modulo]] <- data.frame(
      modulo = modulo,
      nome_modulo = modulos_rgph4[[modulo]]$nome,
      status = "lido",
      arquivo = fonte$arquivo[1],
      aba = fonte$aba[1],
      linhas = nrow(leitura),
      colunas = ncol(leitura),
      erro = NA_character_,
      stringsAsFactors = FALSE
    )
  }
}

status_leitura_modulos <- dplyr::bind_rows(status_leitura_modulos)

arquivo_status_leitura <- file.path(
  pastas_indicadores$bases_analiticas,
  paste0("status_leitura_bases_indicadores_", id_execucao_indicadores, ".csv")
)
salvar_csv_seguro(status_leitura_modulos, arquivo_status_leitura)

# ============================================================
# 9. Padronização de cada base
# ============================================================

if (!exists("variaveis_candidatas", inherits = TRUE)) {
  variaveis_candidatas <- list(
    cod_regiao = c("COD_REGIAO", "REGIAO"),
    cod_setor = c("COD_SETOR", "SETOR"),
    cod_dr = c("COD_DR", "DR"),
    cod_zc = c("COD_ZC", "ZC", "ZONA_CONTROLE"),
    urbano_rural = c("URBANO_RURAL", "MEIO", "MILIEU"),
    agente = c("COD_AGENTE", "ID_AGENTE", "AGENTE"),
    tablet = c("TABLET", "ID_TABLET", "DEVICEID"),
    versao_app = c("VERSAO_APP", "APP_VERSION"),
    versao_xml = c("VERSAO_XML", "XML_VERSION"),
    sexo = c("IND003", "SEXO"),
    idade = c("IDADE", "IDADE_CALCULADA", "IND0082", "IND0081"),
    residencia = c("RESIDENCIA", "ESTATUTO_RESIDENCIA"),
    presenca_noite = c("PRESENCA_NOITE")
  )
}

candidatas_geo_operacionais <- list(
  COD_REGIAO_PAD = c(variaveis_candidatas$cod_regiao, "COD_REGIAO", "REGIAO"),
  COD_SETOR_PAD = c(variaveis_candidatas$cod_setor, "COD_SETOR", "SETOR"),
  COD_DR_PAD = c(variaveis_candidatas$cod_dr, "COD_DR", "DR"),
  COD_ZC_PAD = c(variaveis_candidatas$cod_zc, "COD_ZC", "ZC", "ZONA_CONTROLE"),
  MEIO_PAD = c(variaveis_candidatas$urbano_rural, "URBANO_RURAL", "MEIO", "MILIEU"),
  AGENTE_PAD = c(variaveis_candidatas$agente, "COD_AGENTE", "ID_AGENTE", "AGENTE"),
  TABLET_PAD = c(variaveis_candidatas$tablet, "TABLET", "ID_TABLET", "DEVICEID"),
  VERSAO_APP_PAD = c(variaveis_candidatas$versao_app, "VERSAO_APP", "APP_VERSION"),
  VERSAO_XML_PAD = c(variaveis_candidatas$versao_xml, "VERSAO_XML", "XML_VERSION")
)

padronizar_base_modulo <- function(df, modulo, info_modulo) {
  if (is.null(df) || nrow(df) == 0) return(data.frame())
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  df$MODULO_RGPH4 <- modulo
  df$NOME_MODULO_RGPH4 <- info_modulo$nome
  df$ID_EXECUCAO_INDICADORES <- id_execucao_indicadores
  df$ID_EDIFICIO_PAD <- coalesce_colunas_32(df, c("EDA000", "ID_EDIFICIO", "EDIFICIO_ID"))
  df$ID_ALOJAMENTO_PAD <- coalesce_colunas_32(df, c("ALA000", "ID_ALOJAMENTO", "ALOJAMENTO_ID"))
  df$ID_AGREGADO_PAD <- coalesce_colunas_32(df, c("AFA000", "ID_AGREGADO", "AGREGADO_ID"))
  df$ID_INDIVIDUO_PAD <- coalesce_colunas_32(df, c("INA000", "ID_INDIVIDUO", "INDIVIDUO_ID", "PESSOA_ID"))
  df$ID_EMIGRANTE_PAD <- coalesce_colunas_32(df, c("EMA000", "EIA000", "EMI000", "EMG000", "ID_EMIGRANTE", "ID_EMIGRACAO"))
  df$ID_OBITO_PAD <- coalesce_colunas_32(df, c("MOA000", "MOR000", "MTA000", "ID_OBITO", "ID_MORTALIDADE"))
  df$ID_PRINCIPAL_MODULO_PAD <- coalesce_colunas_32(df, info_modulo$id_principal)
  df$ID_PAI_MODULO_PAD <- coalesce_colunas_32(df, info_modulo$id_pai)
  df$COD_REGIAO_PAD <- padronizar_texto_codigo(coalesce_colunas_32(df, candidatas_geo_operacionais$COD_REGIAO_PAD), largura = 2)
  df$COD_SETOR_PAD <- padronizar_texto_codigo(coalesce_colunas_32(df, candidatas_geo_operacionais$COD_SETOR_PAD), largura = 2)
  df$COD_DR_PAD <- padronizar_texto_codigo(coalesce_colunas_32(df, candidatas_geo_operacionais$COD_DR_PAD), largura = 4)
  df$COD_ZC_PAD <- padronizar_texto_codigo(coalesce_colunas_32(df, candidatas_geo_operacionais$COD_ZC_PAD), largura = NULL)
  df$MEIO_PAD <- padronizar_texto_codigo(coalesce_colunas_32(df, candidatas_geo_operacionais$MEIO_PAD), largura = NULL)
  df$AGENTE_PAD <- padronizar_texto_codigo(coalesce_colunas_32(df, candidatas_geo_operacionais$AGENTE_PAD), largura = NULL)
  df$TABLET_PAD <- padronizar_texto_codigo(coalesce_colunas_32(df, candidatas_geo_operacionais$TABLET_PAD), largura = NULL)
  df$VERSAO_APP_PAD <- padronizar_texto_codigo(coalesce_colunas_32(df, candidatas_geo_operacionais$VERSAO_APP_PAD), largura = NULL)
  df$VERSAO_XML_PAD <- padronizar_texto_codigo(coalesce_colunas_32(df, candidatas_geo_operacionais$VERSAO_XML_PAD), largura = NULL)
  df$SEXO_PAD <- padronizar_texto_codigo(coalesce_colunas_32(df, c(variaveis_candidatas$sexo, "IND003", "SEXO")), largura = NULL)
  df$IDADE_BASE_PAD <- coalesce_numero_32(df, c("IDADE_ANALITICA", "IDADE_INDICADORES", "IDADE_CALCULADA", "IDADE_POR_DATA_PLAUSIBILIDADE", "IDADE_PLAUSIBILIDADE", "IDADE", "IND0082", "IND0081"))
  df$RESIDENCIA_PAD <- padronizar_texto_codigo(coalesce_colunas_32(df, c(variaveis_candidatas$residencia, "RESIDENCIA", "ESTATUTO_RESIDENCIA")), largura = NULL)
  df$PRESENCA_NOITE_PAD <- padronizar_texto_codigo(coalesce_colunas_32(df, c(variaveis_candidatas$presenca_noite, "PRESENCA_NOITE")), largura = NULL)
  if (modulo == "individuo" && exists("adicionar_grupos_etarios", inherits = TRUE) && any(!is.na(df$IDADE_BASE_PAD))) {
    df <- adicionar_grupos_etarios(df, var_idade = "IDADE_BASE_PAD")
  }
  df
}

bases_padronizadas_modulos <- list()
for (modulo in names(modulos_rgph4)) {
  bases_padronizadas_modulos[[modulo]] <- padronizar_base_modulo(
    df = bases_brutas_modulos[[modulo]],
    modulo = modulo,
    info_modulo = modulos_rgph4[[modulo]]
  )
}

# ============================================================
# 9.1. Aplicar tratamento analítico inicial
# ============================================================

diagnostico_tratamento_analitico_lista <- list()
for (modulo in names(bases_padronizadas_modulos)) {
  resultado_tratamento <- aplicar_tratamento_analitico_modulo_32(bases_padronizadas_modulos[[modulo]], modulo)
  bases_padronizadas_modulos[[modulo]] <- resultado_tratamento$base
  diagnostico_tratamento_analitico_lista[[modulo]] <- resultado_tratamento$diagnostico
}

diagnostico_tratamento_analitico <- dplyr::bind_rows(diagnostico_tratamento_analitico_lista)
if (is.null(diagnostico_tratamento_analitico) || nrow(diagnostico_tratamento_analitico) == 0) {
  diagnostico_tratamento_analitico <- data.frame(
    modulo = character(), variavel = character(), variavel_status = character(), variavel_analitica = character(),
    registros = integer(), aplica = integer(), nao_se_aplica = integer(), valor_valido = integer(),
    nao_resposta = integer(), valor_invalido_transformado_branco = integer(), codigo_nao_resposta = character(),
    qtd_valores_validos_dicionario = integer(), stringsAsFactors = FALSE
  )
}

# ============================================================
# 10. Propagação de contexto geográfico e operacional entre módulos
# ============================================================

colunas_contexto_padrao <- c(
  "ID_EDIFICIO_PAD", "ID_ALOJAMENTO_PAD", "ID_AGREGADO_PAD",
  "COD_REGIAO_PAD", "COD_SETOR_PAD", "COD_DR_PAD", "COD_ZC_PAD",
  "MEIO_PAD", "AGENTE_PAD", "TABLET_PAD", "VERSAO_APP_PAD", "VERSAO_XML_PAD"
)

selecionar_contexto <- function(df, chave, prefixo) {
  if (is.null(df) || nrow(df) == 0 || !chave %in% names(df)) return(data.frame())
  cols <- unique(c(chave, colunas_contexto_padrao))
  cols <- cols[cols %in% names(df)]
  out <- df |>
    dplyr::select(dplyr::all_of(cols)) |>
    dplyr::filter(!is.na(.data[[chave]]) & .data[[chave]] != "") |>
    dplyr::distinct(.data[[chave]], .keep_all = TRUE)
  names(out) <- ifelse(names(out) == chave, chave, paste0(prefixo, names(out)))
  out
}

preencher_contexto <- function(df, prefixo) {
  if (is.null(df) || nrow(df) == 0) return(df)
  for (col in c("COD_REGIAO_PAD", "COD_SETOR_PAD", "COD_DR_PAD", "COD_ZC_PAD", "MEIO_PAD", "AGENTE_PAD", "TABLET_PAD", "VERSAO_APP_PAD", "VERSAO_XML_PAD")) {
    col_ctx <- paste0(prefixo, col)
    if (col %in% names(df) && col_ctx %in% names(df)) {
      vazio <- valor_vazio(df[[col]])
      df[[col]][vazio] <- as.character(df[[col_ctx]][vazio])
    }
  }
  df
}

edificio <- bases_padronizadas_modulos$edificio
alojamento <- bases_padronizadas_modulos$alojamento
agregado <- bases_padronizadas_modulos$agregado
individuo <- bases_padronizadas_modulos$individuo
emigracao <- bases_padronizadas_modulos$emigracao
mortalidade <- bases_padronizadas_modulos$mortalidade

ctx_edificio <- selecionar_contexto(edificio, "ID_EDIFICIO_PAD", "CTX_EDIFICIO_")
if (nrow(alojamento) > 0 && nrow(ctx_edificio) > 0 && "ID_EDIFICIO_PAD" %in% names(alojamento)) {
  alojamento <- alojamento |>
    dplyr::left_join(ctx_edificio, by = "ID_EDIFICIO_PAD") |>
    preencher_contexto("CTX_EDIFICIO_")
}

ctx_alojamento <- selecionar_contexto(alojamento, "ID_ALOJAMENTO_PAD", "CTX_ALOJAMENTO_")
if (nrow(agregado) > 0 && nrow(ctx_alojamento) > 0 && "ID_ALOJAMENTO_PAD" %in% names(agregado)) {
  agregado <- agregado |>
    dplyr::left_join(ctx_alojamento, by = "ID_ALOJAMENTO_PAD") |>
    preencher_contexto("CTX_ALOJAMENTO_")
}

ctx_agregado <- selecionar_contexto(agregado, "ID_AGREGADO_PAD", "CTX_AGREGADO_")
if (nrow(individuo) > 0 && nrow(ctx_agregado) > 0 && "ID_AGREGADO_PAD" %in% names(individuo)) {
  individuo <- individuo |>
    dplyr::left_join(ctx_agregado, by = "ID_AGREGADO_PAD") |>
    preencher_contexto("CTX_AGREGADO_")
}
if (nrow(emigracao) > 0 && nrow(ctx_agregado) > 0 && "ID_AGREGADO_PAD" %in% names(emigracao)) {
  emigracao <- emigracao |>
    dplyr::left_join(ctx_agregado, by = "ID_AGREGADO_PAD") |>
    preencher_contexto("CTX_AGREGADO_")
}
if (nrow(mortalidade) > 0 && nrow(ctx_agregado) > 0 && "ID_AGREGADO_PAD" %in% names(mortalidade)) {
  mortalidade <- mortalidade |>
    dplyr::left_join(ctx_agregado, by = "ID_AGREGADO_PAD") |>
    preencher_contexto("CTX_AGREGADO_")
}

bases_analiticas_indicadores <- list(
  edificio = edificio,
  alojamento = alojamento,
  agregado = agregado,
  individuo = individuo,
  emigracao = emigracao,
  mortalidade = mortalidade
)

# Alias de compatibilidade usado por alguns scripts.
bases_indicadores <- bases_analiticas_indicadores

# ============================================================
# 11. Diagnóstico estrutural das bases analíticas
# ============================================================

resumo_base <- function(df, modulo) {
  if (is.null(df) || nrow(df) == 0) {
    return(data.frame(
      modulo = modulo, linhas = 0, colunas = 0, id_principal_preenchido = 0,
      id_principal_duplicado = 0, id_pai_preenchido = 0, cod_regiao_preenchido = 0,
      cod_setor_preenchido = 0, cod_dr_preenchido = 0, meio_preenchido = 0,
      agente_preenchido = 0, tablet_preenchido = 0, stringsAsFactors = FALSE
    ))
  }
  data.frame(
    modulo = modulo,
    linhas = nrow(df),
    colunas = ncol(df),
    id_principal_preenchido = if ("ID_PRINCIPAL_MODULO_PAD" %in% names(df)) contar_nao_vazios(df$ID_PRINCIPAL_MODULO_PAD) else NA_integer_,
    id_principal_duplicado = if ("ID_PRINCIPAL_MODULO_PAD" %in% names(df)) contar_duplicados_nao_vazios(df$ID_PRINCIPAL_MODULO_PAD) else NA_integer_,
    id_pai_preenchido = if ("ID_PAI_MODULO_PAD" %in% names(df)) contar_nao_vazios(df$ID_PAI_MODULO_PAD) else NA_integer_,
    cod_regiao_preenchido = if ("COD_REGIAO_PAD" %in% names(df)) contar_nao_vazios(df$COD_REGIAO_PAD) else NA_integer_,
    cod_setor_preenchido = if ("COD_SETOR_PAD" %in% names(df)) contar_nao_vazios(df$COD_SETOR_PAD) else NA_integer_,
    cod_dr_preenchido = if ("COD_DR_PAD" %in% names(df)) contar_nao_vazios(df$COD_DR_PAD) else NA_integer_,
    meio_preenchido = if ("MEIO_PAD" %in% names(df)) contar_nao_vazios(df$MEIO_PAD) else NA_integer_,
    agente_preenchido = if ("AGENTE_PAD" %in% names(df)) contar_nao_vazios(df$AGENTE_PAD) else NA_integer_,
    tablet_preenchido = if ("TABLET_PAD" %in% names(df)) contar_nao_vazios(df$TABLET_PAD) else NA_integer_,
    stringsAsFactors = FALSE
  )
}

resumo_bases_analiticas <- dplyr::bind_rows(lapply(names(bases_analiticas_indicadores), function(m) resumo_base(bases_analiticas_indicadores[[m]], m)))

calcular_vinculo <- function(filha, pai, chave, nome_vinculo) {
  if (is.null(filha) || is.null(pai) || nrow(filha) == 0 || nrow(pai) == 0 || !chave %in% names(filha) || !chave %in% names(pai)) {
    return(data.frame(
      vinculo = nome_vinculo,
      registros_base_filha = ifelse(is.null(filha), 0, nrow(filha)),
      registros_com_chave_pai = 0,
      registros_com_pai_encontrado = 0,
      registros_sem_pai_encontrado = 0,
      stringsAsFactors = FALSE
    ))
  }
  chaves_pai <- unique(as.character(pai[[chave]][!valor_vazio(pai[[chave]])]))
  chave_filha <- as.character(filha[[chave]])
  com_chave <- !valor_vazio(chave_filha)
  encontrado <- com_chave & chave_filha %in% chaves_pai
  data.frame(
    vinculo = nome_vinculo,
    registros_base_filha = nrow(filha),
    registros_com_chave_pai = sum(com_chave),
    registros_com_pai_encontrado = sum(encontrado),
    registros_sem_pai_encontrado = sum(com_chave & !encontrado),
    stringsAsFactors = FALSE
  )
}

diagnostico_vinculos <- dplyr::bind_rows(
  calcular_vinculo(alojamento, edificio, "ID_EDIFICIO_PAD", "alojamento -> edifício"),
  calcular_vinculo(agregado, alojamento, "ID_ALOJAMENTO_PAD", "agregado -> alojamento"),
  calcular_vinculo(individuo, agregado, "ID_AGREGADO_PAD", "indivíduo -> agregado"),
  calcular_vinculo(emigracao, agregado, "ID_AGREGADO_PAD", "emigração -> agregado"),
  calcular_vinculo(mortalidade, agregado, "ID_AGREGADO_PAD", "mortalidade -> agregado")
)

# ============================================================
# 12. Gravação das bases analíticas
# ============================================================

parametros_script_32 <- list(
  exportar_csv_bases_analiticas = TRUE,
  exportar_rds_bases_analiticas = TRUE,
  exportar_lista_completa_rds = TRUE
)

arquivos_bases_gerados <- list()
for (modulo in names(bases_analiticas_indicadores)) {
  df <- bases_analiticas_indicadores[[modulo]]
  nome_base <- paste0("base_analitica_", modulo, "_", id_execucao_indicadores)
  arq_rds <- file.path(pastas_indicadores$bases_analiticas, paste0(nome_base, ".rds"))
  arq_csv <- file.path(pastas_indicadores$bases_analiticas, paste0(nome_base, ".csv"))
  if (parametros_script_32$exportar_rds_bases_analiticas) salvar_rds_seguro(df, arq_rds)
  if (parametros_script_32$exportar_csv_bases_analiticas && is.data.frame(df)) salvar_csv_seguro(df, arq_csv)
  arquivos_bases_gerados[[modulo]] <- data.frame(
    modulo = modulo,
    tipo = c("rds", "csv"),
    arquivo = c(arq_rds, arq_csv),
    linhas = nrow(df),
    colunas = ncol(df),
    stringsAsFactors = FALSE
  )
}
arquivos_bases_gerados <- dplyr::bind_rows(arquivos_bases_gerados)

arquivo_lista_bases <- file.path(pastas_indicadores$bases_analiticas, paste0("bases_analiticas_indicadores_", id_execucao_indicadores, ".rds"))
arquivo_lista_bases_atual <- file.path(pastas_indicadores$bases_analiticas, "bases_analiticas_indicadores_atual.rds")
arquivo_bases_indicadores <- file.path(pastas_indicadores$bases_analiticas, paste0("bases_indicadores_", id_execucao_indicadores, ".rds"))
arquivo_bases_indicadores_atual <- file.path(pastas_indicadores$bases_analiticas, "bases_indicadores_atual.rds")

if (parametros_script_32$exportar_lista_completa_rds) {
  salvar_rds_seguro(bases_analiticas_indicadores, arquivo_lista_bases)
  salvar_rds_seguro(bases_analiticas_indicadores, arquivo_lista_bases_atual)
  salvar_rds_seguro(bases_indicadores, arquivo_bases_indicadores)
  salvar_rds_seguro(bases_indicadores, arquivo_bases_indicadores_atual)
}

salvar_csv_seguro(resumo_bases_analiticas, file.path(pastas_indicadores$bases_analiticas, paste0("resumo_bases_analiticas_indicadores_", id_execucao_indicadores, ".csv")))
salvar_csv_seguro(diagnostico_vinculos, file.path(pastas_indicadores$bases_analiticas, paste0("diagnostico_vinculos_bases_indicadores_", id_execucao_indicadores, ".csv")))
salvar_csv_seguro(diagnostico_tratamento_analitico, file.path(pastas_indicadores$bases_analiticas, paste0("diagnostico_tratamento_analitico_bases_indicadores_", id_execucao_indicadores, ".csv")))
salvar_csv_seguro(arquivos_bases_gerados, file.path(pastas_indicadores$bases_analiticas, paste0("arquivos_bases_analiticas_gerados_", id_execucao_indicadores, ".csv")))
salvar_csv_seguro(codigos_especiais_analiticos_df, file.path(pastas_indicadores$bases_analiticas, paste0("codigos_especiais_analiticos_aplicados_", id_execucao_indicadores, ".csv")))

produtos_bases_analiticas <- list(
  bases_analiticas_indicadores = bases_analiticas_indicadores,
  bases_indicadores = bases_indicadores,
  inventario_arquivos_bases = inventario_arquivos_bases,
  fontes_modulos = fontes_modulos,
  status_leitura_modulos = status_leitura_modulos,
  resumo_bases_analiticas = resumo_bases_analiticas,
  diagnostico_vinculos = diagnostico_vinculos,
  diagnostico_tratamento_analitico = diagnostico_tratamento_analitico,
  codigos_especiais_analiticos_df = codigos_especiais_analiticos_df,
  arquivos_bases_gerados = arquivos_bases_gerados,
  parametros_script_32 = parametros_script_32
)

salvar_rds_seguro(produtos_bases_analiticas, file.path(pastas_indicadores$bases_analiticas, paste0("produtos_bases_analiticas_indicadores_", id_execucao_indicadores, ".rds")))
salvar_rds_seguro(produtos_bases_analiticas, file.path(pastas_indicadores$bases_analiticas, "produtos_bases_analiticas_indicadores_atual.rds"))

# ============================================================
# 13. Relatório HTML da preparação das bases
# ============================================================

status_html_32 <- function(x) {
  x <- as.character(x)
  ifelse(
    x %in% c("lido", "OK", "TRUE", "sim", "arquivo", "aba_excel"),
    "<span class='ok'>OK</span>",
    ifelse(
      x %in% c("não encontrado", "erro de leitura", "FALSE", "não", "nao_encontrado"),
      paste0("<span class='falha'>", esc_html(x), "</span>"),
      esc_html(x)
    )
  )
}

status_leitura_html <- status_leitura_modulos
status_leitura_html$status <- status_html_32(status_leitura_html$status)

fontes_modulos_html <- fontes_modulos
fontes_modulos_html$tipo_fonte <- status_html_32(fontes_modulos_html$tipo_fonte)

arquivos_script_32 <- data.frame(
  produto = c(
    "inventario_arquivos_bases",
    "selecao_bases_modulos",
    "status_leitura_modulos",
    "bases_analiticas_indicadores_atual",
    "bases_indicadores_atual",
    "diagnostico_tratamento_analitico",
    "relatorio_html"
  ),
  arquivo = c(
    arquivo_inventario,
    arquivo_selecao,
    arquivo_status_leitura,
    arquivo_lista_bases_atual,
    arquivo_bases_indicadores_atual,
    file.path(pastas_indicadores$bases_analiticas, paste0("diagnostico_tratamento_analitico_bases_indicadores_", id_execucao_indicadores, ".csv")),
    NA_character_
  ),
  stringsAsFactors = FALSE
)

corpo_relatorio_32 <- paste0(
  "<h1>RGPH4 - Etapa 3: Preparação das bases analíticas</h1>",
  "<p><strong>ID da execução:</strong> <span class='mono'>", esc_html(id_execucao_indicadores), "</span></p>",
  "<p><strong>Data/hora:</strong> ", esc_html(format(Sys.time(), "%Y-%m-%d %H:%M:%S")), "</p>",
  "<div class='nota'><strong>Aviso metodológico:</strong> As bases geradas são preliminares, sem edição final e sem imputação definitiva. Devem ser usadas apenas para controle interno, análise exploratória e preparação dos indicadores preliminares.</div>",
  "<h2>1. Caminhos usados</h2>",
  criar_tabela_html(data.frame(
    item = c("Pasta raiz", "Pasta de bases", "Pasta de saída", "Pasta de scripts original", "Pasta de scripts usada", "Dicionário SAR"),
    caminho = c(pasta_raiz, pasta_bases, pasta_saida_indicadores, pasta_scripts_config_original, pasta_scripts, arquivo_dicionario_sar_32),
    stringsAsFactors = FALSE
  )),
  "<h2>2. Inventário dos arquivos de bases</h2>",
  criar_tabela_html(inventario_arquivos_bases, max_linhas = 200),
  "<h2>3. Seleção automática das bases por módulo</h2>",
  criar_tabela_html(fontes_modulos_html, max_linhas = 200),
  "<h2>4. Status de leitura dos módulos</h2>",
  criar_tabela_html(status_leitura_html, max_linhas = 200),
  "<h2>5. Resumo estrutural das bases analíticas</h2>",
  criar_tabela_html(resumo_bases_analiticas, max_linhas = 200),
  "<h2>6. Diagnóstico preliminar de vínculos</h2>",
  criar_tabela_html(diagnostico_vinculos, max_linhas = 200),
  "<h2>7. Convenções analíticas aplicadas</h2>",
  criar_tabela_html(codigos_especiais_analiticos_df, max_linhas = 500),
  "<h2>8. Diagnóstico do tratamento analítico</h2>",
  criar_tabela_html(diagnostico_tratamento_analitico, max_linhas = 500),
  "<h2>9. Arquivos gerados</h2>",
  criar_tabela_html(arquivos_bases_gerados, max_linhas = 200),
  "<h2>10. Arquivos principais do script 32</h2>",
  criar_tabela_html(arquivos_script_32, max_linhas = 200),
  "<div class='rodape'>Relatório gerado automaticamente pelo script 32_preparar_bases_analiticas_indicadores.R.</div>"
)

arquivo_relatorio_32 <- file.path(
  pastas_indicadores$bases_analiticas,
  paste0("relatorio_preparacao_bases_analiticas_indicadores_", id_execucao_indicadores, ".html")
)
gerar_html_simples("RGPH4 - Preparação das bases analíticas", corpo_relatorio_32, arquivo_relatorio_32)

arquivo_relatorio_32_relatorios <- file.path(
  pastas_indicadores$relatorios,
  paste0("relatorio_preparacao_bases_analiticas_indicadores_", id_execucao_indicadores, ".html")
)
gerar_html_simples("RGPH4 - Preparação das bases analíticas", corpo_relatorio_32, arquivo_relatorio_32_relatorios)

# Atualiza tabela de arquivos principais com o relatório.
arquivos_script_32$arquivo[arquivos_script_32$produto == "relatorio_html"] <- arquivo_relatorio_32
salvar_csv_seguro(arquivos_script_32, file.path(pastas_indicadores$bases_analiticas, paste0("arquivos_principais_script_32_", id_execucao_indicadores, ".csv")))

# ============================================================
# 14. Resumo final
# ============================================================

fim_script_32 <- Sys.time()
duracao_script_32 <- difftime(fim_script_32, inicio_script_32, units = "secs")

resumo_execucao_script_32 <- data.frame(
  id_execucao_indicadores = id_execucao_indicadores,
  script = "32_preparar_bases_analiticas_indicadores.R",
  inicio = format(inicio_script_32, "%Y-%m-%d %H:%M:%S"),
  fim = format(fim_script_32, "%Y-%m-%d %H:%M:%S"),
  duracao_segundos = as.numeric(duracao_script_32),
  arquivos_inventariados = nrow(inventario_arquivos_bases),
  modulos_previstos = length(modulos_rgph4),
  modulos_lidos = sum(status_leitura_modulos$status == "lido", na.rm = TRUE),
  variaveis_analiticas_criadas = nrow(diagnostico_tratamento_analitico),
  arquivo_bases_analiticas_atual = arquivo_lista_bases_atual,
  arquivo_bases_indicadores_atual = arquivo_bases_indicadores_atual,
  relatorio_html = arquivo_relatorio_32,
  stringsAsFactors = FALSE
)

salvar_csv_seguro(resumo_execucao_script_32, file.path(pastas_indicadores$bases_analiticas, paste0("resumo_execucao_script_32_", id_execucao_indicadores, ".csv")))
salvar_rds_seguro(resumo_execucao_script_32, file.path(pastas_indicadores$bases_analiticas, paste0("resumo_execucao_script_32_", id_execucao_indicadores, ".rds")))

cat("\nPreparação das bases analíticas concluída.\n")
cat("Arquivos inventariados:", nrow(inventario_arquivos_bases), "\n")
cat("Módulos previstos:", length(modulos_rgph4), "\n")
cat("Módulos lidos:", sum(status_leitura_modulos$status == "lido", na.rm = TRUE), "\n")
cat("Variáveis com tratamento analítico:", nrow(diagnostico_tratamento_analitico), "\n")
cat("Arquivo atual bases_analiticas_indicadores:", arquivo_lista_bases_atual, "\n")
cat("Arquivo atual bases_indicadores:", arquivo_bases_indicadores_atual, "\n")
cat("Relatório HTML:", arquivo_relatorio_32, "\n")
cat("Duração:", round(as.numeric(duracao_script_32), 2), "segundos\n")
cat("============================================================\n")
