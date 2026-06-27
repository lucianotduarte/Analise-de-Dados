# ================================================================
# 203_executar_regras_preenchimento_mysql.R
#
# Executa regras de preenchimento/branco esperado no MySQL.
# O R orquestra a execucao; o MySQL faz os filtros pesados.
#
# Saidas:
#   ../../Outputs/output_validacao_regras/execucao_preenchimento_individuo/
#     frequencias_regras_individuo.csv
#     falhas_detalhadas_individuo.csv
#     regras_ignoradas_individuo.csv
#     relatorio_validacao_preenchimento_individuo.html
# ================================================================

options(stringsAsFactors = FALSE)

# ---------- Parametros principais ----------

GERAR_FREQUENCIAS <- TRUE
GERAR_DETALHE <- TRUE

# Nesta primeira versao o catalogo foi criado com status "revisar".
# Depois da revisao da planilha, recomenda-se usar somente "aprovada".
EXECUTAR_STATUS <- c("aprovada", "revisar")

# Limite opcional para testes. Use Inf para trazer todos os ids falhos.
LIMITE_DETALHE_POR_REGRA <- Inf
LOTE_FETCH <- 50000

# Filtros opcionais para testar por area geografica.
# Exemplos: FILTRO_REGIAO <- "01"; FILTRO_SETOR <- "012"; FILTRO_DR <- "0120001"
FILTRO_REGIAO <- NULL
FILTRO_SETOR <- NULL
FILTRO_DR <- "0120001"

# Se TRUE, ignora regras cuja SQL ainda nao foi traduzida para condicao executavel.
IGNORAR_SQL_NAO_EXECUTAVEL <- TRUE

ANALISE_DIR <- normalizePath(file.path(getwd(), "..", ".."), winslash = "/", mustWork = FALSE)
OUTPUT_VALIDACAO_DIR <- file.path(ANALISE_DIR, "Outputs", "output_validacao_regras")

CATALOGO_XLSX_PADRAO <- file.path(
  OUTPUT_VALIDACAO_DIR,
  "catalogo_regras_individuo_v2",
  "catalogo_regras_preenchimento_individuo_v2.xlsx"
)

CATALOGO_JSON_PADRAO <- file.path(
  OUTPUT_VALIDACAO_DIR,
  "catalogo_regras_individuo_v2",
  "catalogo_regras_individuo_v2.json"
)

CATALOGO_XLSX_LEGADO <- file.path(
  OUTPUT_VALIDACAO_DIR,
  "catalogo_regras_individuo",
  "catalogo_regras_preenchimento_individuo.xlsx"
)

CATALOGO_JSON_LEGADO <- file.path(
  OUTPUT_VALIDACAO_DIR,
  "catalogo_regras_individuo",
  "catalogo_regras_individuo.json"
)

if (!exists("CATALOGO_XLSX")) {
  CATALOGO_XLSX <- if (file.exists(CATALOGO_XLSX_PADRAO)) CATALOGO_XLSX_PADRAO else CATALOGO_XLSX_LEGADO
}

if (!exists("CATALOGO_JSON")) {
  CATALOGO_JSON <- if (file.exists(CATALOGO_JSON_PADRAO)) CATALOGO_JSON_PADRAO else CATALOGO_JSON_LEGADO
}

DIR_SAIDA <- file.path(
  OUTPUT_VALIDACAO_DIR,
  "execucao_preenchimento_individuo"
)

dir.create(DIR_SAIDA, recursive = TRUE, showWarnings = FALSE)

ARQ_FREQ <- file.path(DIR_SAIDA, "frequencias_regras_individuo.csv")
ARQ_DETALHE <- file.path(DIR_SAIDA, "falhas_detalhadas_individuo.csv")
ARQ_IGNORADAS <- file.path(DIR_SAIDA, "regras_ignoradas_individuo.csv")
ARQ_HTML <- file.path(DIR_SAIDA, "relatorio_validacao_preenchimento_individuo.html")

# ---------- Conexao MySQL ----------

abrir_conexao <- function() {
  if (!requireNamespace("DBI", quietly = TRUE)) {
    stop("Pacote DBI nao encontrado.")
  }

  mysql_password <- Sys.getenv("RGPH_MYSQL_PASSWORD", unset = "")
  if (!nzchar(mysql_password)) {
    stop("Defina RGPH_MYSQL_PASSWORD antes de conectar ao MySQL.", call. = FALSE)
  }

  if (requireNamespace("RMariaDB", quietly = TRUE)) {
    return(DBI::dbConnect(
      RMariaDB::MariaDB(),
      user = Sys.getenv("RGPH_MYSQL_USER", "ruser"),
      password = mysql_password,
      dbname = Sys.getenv("RGPH_MYSQL_DB", "gbrgphsar"),
      port = as.integer(Sys.getenv("RGPH_MYSQL_PORT", "3306")),
      host = Sys.getenv("RGPH_MYSQL_HOST", "192.168.1.158")
    ))
  }

  if (requireNamespace("RMySQL", quietly = TRUE)) {
    return(DBI::dbConnect(
      RMySQL::MySQL(),
      user = Sys.getenv("RGPH_MYSQL_USER", "ruser"),
      password = mysql_password,
      dbname = Sys.getenv("RGPH_MYSQL_DB", "gbrgphsar"),
      port = as.integer(Sys.getenv("RGPH_MYSQL_PORT", "3306")),
      host = Sys.getenv("RGPH_MYSQL_HOST", "192.168.1.158")
    ))
  }

  stop("Instale RMariaDB ou RMySQL para conectar ao MySQL.")
}

# ---------- Utilitarios ----------

msg <- function(...) {
  cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "-", ..., "\n")
}

sql_txt <- function(x) {
  paste0("'", gsub("'", "''", ifelse(is.na(x), "", x), fixed = TRUE), "'")
}

sql_id <- function(x) {
  paste0("`", gsub("`", "``", x, fixed = TRUE), "`")
}

is_blank <- function(x) {
  is.na(x) | trimws(as.character(x)) == ""
}

csv_append <- function(df, path) {
  if (!nrow(df)) return(invisible(FALSE))
  write.table(
    df,
    file = path,
    sep = ";",
    dec = ",",
    row.names = FALSE,
    col.names = !file.exists(path),
    append = file.exists(path),
    quote = TRUE,
    qmethod = "double",
    fileEncoding = "UTF-8"
  )
  invisible(TRUE)
}

normalizar_catalogo <- function(regras) {
  if (!"descricao_regra" %in% names(regras) && "mensagem_falha" %in% names(regras)) {
    regras$descricao_regra <- regras$mensagem_falha
  }

  nomes_obrig <- c(
    "id_regra", "tabela", "variavel", "tipo_violacao", "universo_base",
    "condicao_violacao_sql", "descricao_regra", "origem_regra",
    "status_revisao"
  )
  for (nm in nomes_obrig) {
    if (!nm %in% names(regras)) regras[[nm]] <- ""
  }
  regras[] <- lapply(regras, function(x) {
    x <- as.character(x)
    x[is.na(x)] <- ""
    x
  })
  regras
}

ler_catalogo_regras <- function() {
  if (file.exists(CATALOGO_XLSX) && requireNamespace("readxl", quietly = TRUE)) {
    msg("Lendo catalogo em Excel:", CATALOGO_XLSX)
    abas <- readxl::excel_sheets(CATALOGO_XLSX)
    aba_regras <- if ("02_regras" %in% abas) {
      "02_regras"
    } else if ("02_regras_individuo" %in% abas) {
      "02_regras_individuo"
    } else {
      stop("Aba de regras nao encontrada no catalogo: esperado 02_regras ou 02_regras_individuo.")
    }
    regras <- as.data.frame(readxl::read_excel(CATALOGO_XLSX, sheet = aba_regras))
    return(normalizar_catalogo(regras))
  }

  if (file.exists(CATALOGO_JSON) && requireNamespace("jsonlite", quietly = TRUE)) {
    msg("Lendo catalogo em JSON:", CATALOGO_JSON)
    obj <- jsonlite::fromJSON(CATALOGO_JSON, simplifyDataFrame = TRUE)
    return(normalizar_catalogo(as.data.frame(obj$rules)))
  }

  stop(
    "Nao foi possivel ler o catalogo. Instale readxl para ler o XLSX ",
    "ou jsonlite para ler o JSON."
  )
}

sql_nao_executavel <- function(sql) {
  sql <- as.character(sql)
  is_blank(sql) |
    grepl("traduzir evento XML|unselect de|/\\*|\\*/", sql, ignore.case = TRUE) |
    grepl("\\[[A-Za-z0-9_]+\\]", sql)
}

montar_filtro_geografico <- function(colunas) {
  filtros <- character()

  if (!is.null(FILTRO_REGIAO)) {
    if ("COD_REGIAO" %in% colunas) {
      filtros <- c(filtros, paste0(sql_id("COD_REGIAO"), " = ", sql_txt(FILTRO_REGIAO)))
    } else {
      filtros <- c(filtros, paste0("SUBSTRING(", sql_id("id"), ", 1, 2) = ", sql_txt(FILTRO_REGIAO)))
    }
  }

  if (!is.null(FILTRO_SETOR)) {
    if ("COD_SETOR" %in% colunas) {
      filtros <- c(filtros, paste0(sql_id("COD_SETOR"), " = ", sql_txt(FILTRO_SETOR)))
    } else {
      filtros <- c(filtros, paste0("SUBSTRING(", sql_id("id"), ", 1, 3) = ", sql_txt(FILTRO_SETOR)))
    }
  }

  if (!is.null(FILTRO_DR)) {
    if ("COD_DR" %in% colunas) {
      filtros <- c(filtros, paste0(sql_id("COD_DR"), " = ", sql_txt(FILTRO_DR)))
    } else {
      filtros <- c(filtros, paste0("SUBSTRING(", sql_id("id"), ", 1, 7) = ", sql_txt(FILTRO_DR)))
    }
  }

  if (!length(filtros)) return("")
  paste(" AND", paste(filtros, collapse = " AND "))
}

select_geo <- function(colunas) {
  c(
    if ("id" %in% colunas) paste0(sql_id("id"), " AS id_registro") else "NULL AS id_registro",
    if ("id_ponto" %in% colunas) paste0(sql_id("id_ponto"), " AS id_ponto") else "NULL AS id_ponto",
    if ("COD_REGIAO" %in% colunas) paste0(sql_id("COD_REGIAO"), " AS COD_REGIAO") else paste0("SUBSTRING(", sql_id("id"), ", 1, 2) AS COD_REGIAO"),
    if ("COD_SETOR" %in% colunas) paste0(sql_id("COD_SETOR"), " AS COD_SETOR") else paste0("SUBSTRING(", sql_id("id"), ", 1, 3) AS COD_SETOR"),
    if ("COD_DR" %in% colunas) paste0(sql_id("COD_DR"), " AS COD_DR") else paste0("SUBSTRING(", sql_id("id"), ", 1, 7) AS COD_DR")
  )
}

obter_colunas_tabela <- function(con, tabela) {
  sql <- paste0(
    "SELECT COLUMN_NAME FROM INFORMATION_SCHEMA.COLUMNS ",
    "WHERE TABLE_SCHEMA = DATABASE() AND TABLE_NAME = ", sql_txt(tabela), " ",
    "ORDER BY ORDINAL_POSITION"
  )
  DBI::dbGetQuery(con, sql)$COLUMN_NAME
}

executar_count <- function(con, regra, filtro_geo) {
  sql <- paste0(
    "SELECT COUNT(*) AS n_violacoes FROM ",
    sql_id(regra$tabela),
    " WHERE ",
    regra$condicao_violacao_sql,
    filtro_geo
  )
  DBI::dbGetQuery(con, sql)$n_violacoes[1]
}

executar_detalhe <- function(con, regra, colunas, filtro_geo, limite) {
  valor_observado <- if (regra$variavel %in% colunas) {
    paste0("CAST(", sql_id(regra$variavel), " AS CHAR) AS valor_observado")
  } else {
    "NULL AS valor_observado"
  }

  limite_sql <- ""
  if (is.finite(limite)) {
    limite_sql <- paste0(" LIMIT ", as.integer(limite))
  }

  sql <- paste0(
    "SELECT ",
    paste(
      c(
        select_geo(colunas),
        paste0(sql_txt(regra$id_regra), " AS id_regra"),
        paste0(sql_txt(regra$tabela), " AS tabela"),
        paste0(sql_txt(regra$variavel), " AS variavel"),
        paste0(sql_txt(regra$tipo_violacao), " AS tipo_violacao"),
        paste0(sql_txt(regra$descricao_regra), " AS descricao_regra"),
        valor_observado
      ),
      collapse = ", "
    ),
    " FROM ", sql_id(regra$tabela),
    " WHERE ", regra$condicao_violacao_sql,
    filtro_geo,
    limite_sql
  )

  rs <- DBI::dbSendQuery(con, sql)
  on.exit(try(DBI::dbClearResult(rs), silent = TRUE), add = TRUE)

  total <- 0L
  repeat {
    bloco <- DBI::dbFetch(rs, n = LOTE_FETCH)
    if (!nrow(bloco)) break
    csv_append(bloco, ARQ_DETALHE)
    total <- total + nrow(bloco)
  }
  total
}

gerar_html <- function(freq, ignoradas) {
  total_regras <- nrow(freq)
  total_falhas <- sum(freq$n_violacoes, na.rm = TRUE)
  regras_com_falha <- sum(freq$n_violacoes > 0, na.rm = TRUE)

  freq_ord <- freq[order(-freq$n_violacoes, freq$id_regra), ]
  top <- head(freq_ord, 200)

  html_escape <- function(x) {
    x <- as.character(x)
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    x <- gsub(">", "&gt;", x, fixed = TRUE)
    x
  }

  linhas_top <- apply(top, 1, function(r) {
    paste0(
      "<tr>",
      "<td>", html_escape(r[["id_regra"]]), "</td>",
      "<td>", html_escape(r[["variavel"]]), "</td>",
      "<td>", html_escape(r[["tipo_violacao"]]), "</td>",
      "<td class='num'>", format(as.numeric(r[["n_violacoes"]]), big.mark = ".", decimal.mark = ","), "</td>",
      "<td>", html_escape(r[["descricao_regra"]]), "</td>",
      "</tr>"
    )
  })

  html <- c(
    "<!doctype html>",
    "<html><head><meta charset='utf-8'>",
    "<title>Relatorio de validacao - individuo</title>",
    "<style>",
    "body{font-family:Arial,sans-serif;margin:24px;color:#1f2937}",
    "h1{font-size:22px}",
    ".card{display:inline-block;border:1px solid #d1d5db;padding:12px 16px;margin:0 12px 12px 0;border-radius:6px;background:#f9fafb}",
    ".metric{font-size:24px;font-weight:bold;color:#1f4e79}",
    "table{border-collapse:collapse;width:100%;font-size:12px}",
    "th{background:#1f4e79;color:white;text-align:left;padding:6px}",
    "td{border-bottom:1px solid #e5e7eb;padding:6px;vertical-align:top}",
    ".num{text-align:right}",
    "</style></head><body>",
    "<h1>Relatorio de validacao de preenchimento - individuo</h1>",
    paste0("<p>Gerado em: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "</p>"),
    paste0("<div class='card'><div>Regras executadas</div><div class='metric'>", total_regras, "</div></div>"),
    paste0("<div class='card'><div>Regras com falha</div><div class='metric'>", regras_com_falha, "</div></div>"),
    paste0("<div class='card'><div>Total de falhas</div><div class='metric'>", format(total_falhas, big.mark = ".", decimal.mark = ","), "</div></div>"),
    paste0("<div class='card'><div>Regras ignoradas</div><div class='metric'>", nrow(ignoradas), "</div></div>"),
    "<h2>Top regras por numero de violacoes</h2>",
    "<table><thead><tr><th>ID regra</th><th>Variavel</th><th>Tipo</th><th>Violacoes</th><th>Descricao</th></tr></thead><tbody>",
    linhas_top,
    "</tbody></table>",
    "<h2>Arquivos gerados</h2>",
    "<ul>",
    paste0("<li>", html_escape(normalizePath(ARQ_FREQ, winslash = "/", mustWork = FALSE)), "</li>"),
    paste0("<li>", html_escape(normalizePath(ARQ_DETALHE, winslash = "/", mustWork = FALSE)), "</li>"),
    paste0("<li>", html_escape(normalizePath(ARQ_IGNORADAS, winslash = "/", mustWork = FALSE)), "</li>"),
    "</ul>",
    "</body></html>"
  )

  writeLines(html, ARQ_HTML, useBytes = TRUE)
}

# ---------- Execucao ----------

if (file.exists(ARQ_FREQ)) file.remove(ARQ_FREQ)
if (file.exists(ARQ_DETALHE)) file.remove(ARQ_DETALHE)
if (file.exists(ARQ_IGNORADAS)) file.remove(ARQ_IGNORADAS)
if (file.exists(ARQ_HTML)) file.remove(ARQ_HTML)

regras <- ler_catalogo_regras()
regras <- regras[regras$tabela == "individuo", ]
regras <- regras[regras$status_revisao %in% EXECUTAR_STATUS, ]

msg("Regras candidatas apos filtro de status:", nrow(regras))

con <- abrir_conexao()
on.exit(try(DBI::dbDisconnect(con), silent = TRUE), add = TRUE)

colunas_individuo <- obter_colunas_tabela(con, "individuo")
filtro_geo <- montar_filtro_geografico(colunas_individuo)

ignoradas <- data.frame()

if (IGNORAR_SQL_NAO_EXECUTAVEL) {
  idx_bad_sql <- sql_nao_executavel(regras$condicao_violacao_sql)
  if (any(idx_bad_sql)) {
    ignoradas <- rbind(
      ignoradas,
      data.frame(
        id_regra = regras$id_regra[idx_bad_sql],
        variavel = regras$variavel[idx_bad_sql],
        motivo = "condicao_sql_nao_executavel",
        condicao_violacao_sql = regras$condicao_violacao_sql[idx_bad_sql]
      )
    )
    regras <- regras[!idx_bad_sql, ]
  }
}

idx_col_missing <- !(regras$variavel %in% colunas_individuo) &
  !(regras$variavel %in% c("", "NA"))

if (any(idx_col_missing)) {
  ignoradas <- rbind(
    ignoradas,
    data.frame(
      id_regra = regras$id_regra[idx_col_missing],
      variavel = regras$variavel[idx_col_missing],
      motivo = "variavel_nao_encontrada_na_tabela",
      condicao_violacao_sql = regras$condicao_violacao_sql[idx_col_missing]
    )
  )
  regras <- regras[!idx_col_missing, ]
}

if (nrow(ignoradas)) {
  csv_append(ignoradas, ARQ_IGNORADAS)
}

msg("Regras executaveis:", nrow(regras))
if (nzchar(filtro_geo)) msg("Filtro geografico aplicado:", filtro_geo)

freq <- data.frame()

if (GERAR_FREQUENCIAS) {
  for (i in seq_len(nrow(regras))) {
    regra <- regras[i, ]
    msg("COUNT", i, "de", nrow(regras), "-", regra$id_regra, regra$variavel)
    n_viol <- NA_real_
    erro <- ""

    n_viol <- tryCatch(
      executar_count(con, regra, filtro_geo),
      error = function(e) {
        erro <<- conditionMessage(e)
        NA_real_
      }
    )

    linha <- data.frame(
      id_regra = regra$id_regra,
      tabela = regra$tabela,
      variavel = regra$variavel,
      tipo_violacao = regra$tipo_violacao,
      universo_base = regra$universo_base,
      origem_regra = regra$origem_regra,
      status_revisao = regra$status_revisao,
      n_violacoes = n_viol,
      erro_execucao = erro,
      descricao_regra = regra$descricao_regra,
      condicao_violacao_sql = regra$condicao_violacao_sql
    )
    csv_append(linha, ARQ_FREQ)
    freq <- rbind(freq, linha)
  }
}

if (GERAR_DETALHE && nrow(freq)) {
  regras_com_falha <- merge(
    regras,
    freq[
      freq$n_violacoes > 0 & (is.na(freq$erro_execucao) | freq$erro_execucao == ""),
      c("id_regra", "n_violacoes")
    ],
    by = "id_regra",
    all = FALSE
  )

  msg("Regras com falhas para detalhe:", nrow(regras_com_falha))

  for (i in seq_len(nrow(regras_com_falha))) {
    regra <- regras_com_falha[i, ]
    msg("DETALHE", i, "de", nrow(regras_com_falha), "-", regra$id_regra, regra$variavel)
    tryCatch(
      executar_detalhe(con, regra, colunas_individuo, filtro_geo, LIMITE_DETALHE_POR_REGRA),
      error = function(e) {
        linha_erro <- data.frame(
          id_regra = regra$id_regra,
          variavel = regra$variavel,
          motivo = paste0("erro_detalhe: ", conditionMessage(e)),
          condicao_violacao_sql = regra$condicao_violacao_sql
        )
        csv_append(linha_erro, ARQ_IGNORADAS)
      }
    )
  }
}

if (nrow(freq)) {
  gerar_html(freq, ignoradas)
}

msg("Concluido.")
msg("Frequencias:", normalizePath(ARQ_FREQ, winslash = "/", mustWork = FALSE))
msg("Detalhe:", normalizePath(ARQ_DETALHE, winslash = "/", mustWork = FALSE))
msg("Ignoradas:", normalizePath(ARQ_IGNORADAS, winslash = "/", mustWork = FALSE))
msg("HTML:", normalizePath(ARQ_HTML, winslash = "/", mustWork = FALSE))
