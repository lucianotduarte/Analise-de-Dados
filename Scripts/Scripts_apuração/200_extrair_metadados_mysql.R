# ============================================================
# 200_extrair_metadados_mysql.R
# RGPH4 - Inventario inicial de metadados do MySQL
# ============================================================
# Objetivo:
# - Conectar ao MySQL em modo somente leitura;
# - Listar tabelas e views de um schema;
# - Extrair metadados de todas as colunas;
# - Extrair chaves, indices e definicoes de views quando permitido;
# - Gravar todos os outputs localmente, sem criar objetos no servidor.
#
# Como usar:
# 1) Defina variaveis de ambiente no Windows/R antes de executar:
#      MYSQL_HOST
#      MYSQL_PORT
#      MYSQL_DB
#      MYSQL_USER
#      MYSQL_PASSWORD
#
# 2) Execute:
#      source("200_extrair_metadados_mysql.R")
#
# Tambem e possivel definir objetos antes do source:
#      mysql_host <- "servidor"
#      mysql_port <- 3306
#      mysql_db <- "nome_banco"
#      mysql_user <- "usuario"
#      mysql_password <- "senha"
#      mysql_schema <- "nome_schema"
#
# Nesta versao inicial ficam desativadas as etapas pesadas:
# - COUNT(*) por tabela/view;
# - perfil de NULL, string vazia e brancos por coluna.
# O script fica restrito a leitura dos metadados do INFORMATION_SCHEMA.
# ============================================================

options(stringsAsFactors = FALSE)
options(scipen = 999)

versao_biblioteca_r <- paste(R.version$major, strsplit(R.version$minor, ".", fixed = TRUE)[[1]][1], sep = ".")
bibliotecas_usuario_r <- unique(c(
  file.path(Sys.getenv("LOCALAPPDATA"), "R", "win-library", versao_biblioteca_r),
  "C:/Users/INEGBP107/AppData/Local/R/win-library/4.6"
))
bibliotecas_usuario_r <- bibliotecas_usuario_r[dir.exists(bibliotecas_usuario_r)]
if (length(bibliotecas_usuario_r) > 0) {
  .libPaths(unique(c(bibliotecas_usuario_r, .libPaths())))
}

inicio_metadados_mysql <- Sys.time()


# ------------------------------------------------------------
# 1. Funcoes auxiliares
# ------------------------------------------------------------

valor_config <- function(nome_objeto, nome_env, padrao = NA_character_) {
  if (exists(nome_objeto, envir = .GlobalEnv)) {
    valor <- get(nome_objeto, envir = .GlobalEnv)
    if (!is.null(valor) && length(valor) > 0 && !is.na(valor[1]) && nzchar(as.character(valor[1]))) {
      return(as.character(valor[1]))
    }
  }

  valor <- Sys.getenv(nome_env, unset = "")
  if (nzchar(valor)) return(valor)

  padrao
}

valor_logico_config <- function(nome_objeto, nome_env, padrao = FALSE) {
  if (exists(nome_objeto, envir = .GlobalEnv)) {
    return(isTRUE(get(nome_objeto, envir = .GlobalEnv)))
  }

  valor <- tolower(Sys.getenv(nome_env, unset = ""))
  if (valor %in% c("1", "true", "t", "yes", "y", "sim", "s")) return(TRUE)
  if (valor %in% c("0", "false", "f", "no", "n", "nao")) return(FALSE)

  padrao
}

mensagem <- function(...) {
  cat(format(Sys.time(), "[%Y-%m-%d %H:%M:%S]"), ..., "\n")
}

escapar_html <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  x
}

gerar_linhas_tabela_html <- function(df, colunas, mensagem_vazia = "Nenhum registro encontrado.") {
  if (is.null(df) || nrow(df) == 0) {
    return(paste0("<tr><td colspan='", length(colunas), "' class='vazio'>", mensagem_vazia, "</td></tr>"))
  }

  colunas_existentes <- colunas[colunas %in% names(df)]
  linhas <- apply(df[, colunas_existentes, drop = FALSE], 1, function(linha) {
    paste0("<tr>", paste0("<td>", escapar_html(linha), "</td>", collapse = ""), "</tr>")
  })

  paste(linhas, collapse = "\n")
}

salvar_csv2 <- function(df, arquivo) {
  if (!dir.exists(dirname(arquivo))) {
    dir.create(dirname(arquivo), recursive = TRUE, showWarnings = FALSE)
  }

  if (requireNamespace("readr", quietly = TRUE)) {
    readr::write_csv2(df, arquivo)
  } else {
    write.csv2(df, arquivo, row.names = FALSE, fileEncoding = "UTF-8")
  }

  arquivo
}

quote_sql_string <- function(x) {
  paste0("'", gsub("'", "''", as.character(x), fixed = TRUE), "'")
}

quote_ident_mysql <- function(x) {
  paste0("`", gsub("`", "``", as.character(x), fixed = TRUE), "`")
}

db_get_query_seguro <- function(con, sql, descricao = "consulta") {
  tryCatch(
    DBI::dbGetQuery(con, sql),
    error = function(e) {
      warning(paste0("Falha em ", descricao, ": ", conditionMessage(e)))
      data.frame()
    }
  )
}


# ------------------------------------------------------------
# 2. Parametros de conexao e saida
# ------------------------------------------------------------

mysql_host <- valor_config("mysql_host", "MYSQL_HOST", "192.168.1.158")
mysql_port <- as.integer(valor_config("mysql_port", "MYSQL_PORT", "3306"))
mysql_db <- valor_config("mysql_db", "MYSQL_DB", "gbrgphsar")
mysql_user <- valor_config("mysql_user", "MYSQL_USER", "ruser")
mysql_password <- valor_config("mysql_password", "MYSQL_PASSWORD", NA_character_)
mysql_schema <- valor_config("mysql_schema", "MYSQL_SCHEMA", mysql_db)

if (is.na(mysql_host) || !nzchar(mysql_host)) stop("MYSQL_HOST ou objeto mysql_host nao definido.")
if (is.na(mysql_db) || !nzchar(mysql_db)) stop("MYSQL_DB ou objeto mysql_db nao definido.")
if (is.na(mysql_user) || !nzchar(mysql_user)) stop("MYSQL_USER ou objeto mysql_user nao definido.")
if (is.na(mysql_password) || !nzchar(mysql_password)) stop("MYSQL_PASSWORD ou objeto mysql_password nao definido.")
if (is.na(mysql_schema) || !nzchar(mysql_schema)) mysql_schema <- mysql_db

if (!exists("pasta_output_metadados_mysql")) {
  analise_dir <- normalizePath(file.path(getwd(), "..", ".."), winslash = "/", mustWork = FALSE)
  pasta_output_metadados_mysql <- file.path(analise_dir, "Outputs", "output_validacao_regras", "metadados_mysql")
}

if (!dir.exists(pasta_output_metadados_mysql)) {
  dir.create(pasta_output_metadados_mysql, recursive = TRUE, showWarnings = FALSE)
}

id_execucao_metadados_mysql <- format(inicio_metadados_mysql, "%Y%m%d_%H%M%S")


# ------------------------------------------------------------
# 3. Pacotes e conexao
# ------------------------------------------------------------

if (!requireNamespace("DBI", quietly = TRUE)) {
  stop("Pacote DBI nao instalado.")
}

driver_mysql <- NULL
driver_nome <- NA_character_

if (requireNamespace("RMariaDB", quietly = TRUE)) {
  driver_mysql <- RMariaDB::MariaDB()
  driver_nome <- "RMariaDB"
} else if (requireNamespace("RMySQL", quietly = TRUE)) {
  driver_mysql <- RMySQL::MySQL()
  driver_nome <- "RMySQL"
} else {
  stop("Nenhum driver MySQL encontrado. Instale RMariaDB ou RMySQL.")
}

mensagem("Conectando ao MySQL com driver", driver_nome, "no host", mysql_host, "schema", mysql_schema)

con <- DBI::dbConnect(
  driver_mysql,
  host = mysql_host,
  port = mysql_port,
  dbname = mysql_db,
  user = mysql_user,
  password = mysql_password
)

on.exit({
  try(DBI::dbDisconnect(con), silent = TRUE)
}, add = TRUE)

try(DBI::dbExecute(con, "SET NAMES utf8mb4"), silent = TRUE)


# ------------------------------------------------------------
# 4. Consultas de metadados
# ------------------------------------------------------------

schema_sql <- quote_sql_string(mysql_schema)

sql_tabelas <- paste0(
  "SELECT
     TABLE_SCHEMA,
     TABLE_NAME,
     TABLE_TYPE,
     ENGINE,
     VERSION,
     ROW_FORMAT,
     TABLE_ROWS,
     AVG_ROW_LENGTH,
     DATA_LENGTH,
     INDEX_LENGTH,
     AUTO_INCREMENT,
     CREATE_TIME,
     UPDATE_TIME,
     TABLE_COLLATION,
     TABLE_COMMENT
   FROM INFORMATION_SCHEMA.TABLES
   WHERE TABLE_SCHEMA = ", schema_sql, "
   ORDER BY TABLE_TYPE, TABLE_NAME"
)

sql_colunas <- paste0(
  "SELECT
     c.TABLE_SCHEMA,
     c.TABLE_NAME,
     t.TABLE_TYPE,
     c.ORDINAL_POSITION,
     c.COLUMN_NAME,
     c.COLUMN_TYPE,
     c.DATA_TYPE,
     c.CHARACTER_MAXIMUM_LENGTH,
     c.NUMERIC_PRECISION,
     c.NUMERIC_SCALE,
     c.DATETIME_PRECISION,
     c.IS_NULLABLE,
     c.COLUMN_DEFAULT,
     c.COLUMN_KEY,
     c.EXTRA,
     c.COLLATION_NAME,
     c.COLUMN_COMMENT
   FROM INFORMATION_SCHEMA.COLUMNS c
   LEFT JOIN INFORMATION_SCHEMA.TABLES t
     ON t.TABLE_SCHEMA = c.TABLE_SCHEMA
    AND t.TABLE_NAME = c.TABLE_NAME
   WHERE c.TABLE_SCHEMA = ", schema_sql, "
   ORDER BY c.TABLE_NAME, c.ORDINAL_POSITION"
)

sql_chaves <- paste0(
  "SELECT
     TABLE_SCHEMA,
     TABLE_NAME,
     CONSTRAINT_NAME,
     COLUMN_NAME,
     ORDINAL_POSITION,
     POSITION_IN_UNIQUE_CONSTRAINT,
     REFERENCED_TABLE_SCHEMA,
     REFERENCED_TABLE_NAME,
     REFERENCED_COLUMN_NAME
   FROM INFORMATION_SCHEMA.KEY_COLUMN_USAGE
   WHERE TABLE_SCHEMA = ", schema_sql, "
   ORDER BY TABLE_NAME, CONSTRAINT_NAME, ORDINAL_POSITION"
)

sql_indices <- paste0(
  "SELECT
     TABLE_SCHEMA,
     TABLE_NAME,
     INDEX_NAME,
     NON_UNIQUE,
     SEQ_IN_INDEX,
     COLUMN_NAME,
     COLLATION,
     CARDINALITY,
     SUB_PART,
     NULLABLE,
     INDEX_TYPE,
     COMMENT,
     INDEX_COMMENT
   FROM INFORMATION_SCHEMA.STATISTICS
   WHERE TABLE_SCHEMA = ", schema_sql, "
   ORDER BY TABLE_NAME, INDEX_NAME, SEQ_IN_INDEX"
)

sql_views <- paste0(
  "SELECT
     TABLE_SCHEMA,
     TABLE_NAME,
     VIEW_DEFINITION,
     CHECK_OPTION,
     IS_UPDATABLE,
     DEFINER,
     SECURITY_TYPE,
     CHARACTER_SET_CLIENT,
     COLLATION_CONNECTION
   FROM INFORMATION_SCHEMA.VIEWS
   WHERE TABLE_SCHEMA = ", schema_sql, "
   ORDER BY TABLE_NAME"
)

tabelas_mysql <- db_get_query_seguro(con, sql_tabelas, "metadados de tabelas/views")
colunas_mysql <- db_get_query_seguro(con, sql_colunas, "metadados de colunas")
chaves_mysql <- db_get_query_seguro(con, sql_chaves, "metadados de chaves")
indices_mysql <- db_get_query_seguro(con, sql_indices, "metadados de indices")
views_mysql <- db_get_query_seguro(con, sql_views, "metadados de views")


# ------------------------------------------------------------
# 5. Diagnosticos derivados
# ------------------------------------------------------------

resumo_tabelas_mysql <- data.frame(
  item = c(
    "schema",
    "driver",
    "total_objetos",
    "total_tabelas_base",
    "total_views",
    "total_colunas",
    "total_chaves",
    "total_indices",
    "data_hora_execucao"
  ),
  valor = c(
    mysql_schema,
    driver_nome,
    nrow(tabelas_mysql),
    sum(tabelas_mysql$TABLE_TYPE == "BASE TABLE", na.rm = TRUE),
    sum(tabelas_mysql$TABLE_TYPE == "VIEW", na.rm = TRUE),
    nrow(colunas_mysql),
    nrow(chaves_mysql),
    nrow(indices_mysql),
    as.character(inicio_metadados_mysql)
  ),
  stringsAsFactors = FALSE
)

resumo_colunas_por_tipo_mysql <- data.frame()
if (nrow(colunas_mysql) > 0) {
  resumo_colunas_por_tipo_mysql <- as.data.frame(
    as.data.frame(table(colunas_mysql$DATA_TYPE), stringsAsFactors = FALSE),
    stringsAsFactors = FALSE
  )
  names(resumo_colunas_por_tipo_mysql) <- c("DATA_TYPE", "qtd_colunas")
  resumo_colunas_por_tipo_mysql <- resumo_colunas_por_tipo_mysql[order(-resumo_colunas_por_tipo_mysql$qtd_colunas), ]
}

colunas_potencialmente_texto_vazio <- data.frame()
if (nrow(colunas_mysql) > 0) {
  colunas_potencialmente_texto_vazio <- colunas_mysql[
    tolower(as.character(colunas_mysql$DATA_TYPE)) %in% c("char", "varchar", "text", "tinytext", "mediumtext", "longtext"),
    c("TABLE_SCHEMA", "TABLE_NAME", "COLUMN_NAME", "DATA_TYPE", "COLUMN_TYPE", "IS_NULLABLE", "CHARACTER_MAXIMUM_LENGTH"),
    drop = FALSE
  ]
}


# ------------------------------------------------------------
# 6. Gravar outputs locais
# ------------------------------------------------------------

arquivo_tabelas <- file.path(pasta_output_metadados_mysql, "mysql_tabelas_views.csv")
arquivo_colunas <- file.path(pasta_output_metadados_mysql, "mysql_colunas.csv")
arquivo_chaves <- file.path(pasta_output_metadados_mysql, "mysql_chaves.csv")
arquivo_indices <- file.path(pasta_output_metadados_mysql, "mysql_indices.csv")
arquivo_views <- file.path(pasta_output_metadados_mysql, "mysql_views.csv")
arquivo_resumo <- file.path(pasta_output_metadados_mysql, "mysql_resumo_metadados.csv")
arquivo_tipos <- file.path(pasta_output_metadados_mysql, "mysql_resumo_colunas_por_tipo.csv")
arquivo_texto <- file.path(pasta_output_metadados_mysql, "mysql_colunas_texto_potencial_vazio.csv")
arquivo_html <- file.path(pasta_output_metadados_mysql, "relatorio_metadados_mysql.html")

salvar_csv2(tabelas_mysql, arquivo_tabelas)
salvar_csv2(colunas_mysql, arquivo_colunas)
salvar_csv2(chaves_mysql, arquivo_chaves)
salvar_csv2(indices_mysql, arquivo_indices)
salvar_csv2(views_mysql, arquivo_views)
salvar_csv2(resumo_tabelas_mysql, arquivo_resumo)
salvar_csv2(resumo_colunas_por_tipo_mysql, arquivo_tipos)
salvar_csv2(colunas_potencialmente_texto_vazio, arquivo_texto)


# ------------------------------------------------------------
# 7. Relatorio HTML simples
# ------------------------------------------------------------

top_tabelas_html <- tabelas_mysql
if (nrow(top_tabelas_html) > 60) top_tabelas_html <- top_tabelas_html[seq_len(60), , drop = FALSE]

top_colunas_html <- colunas_mysql
if (nrow(top_colunas_html) > 120) top_colunas_html <- top_colunas_html[seq_len(120), , drop = FALSE]

html <- paste0(
  "<!DOCTYPE html>
<html lang='pt'>
<head>
<meta charset='UTF-8'>
<title>Metadados MySQL - RGPH4</title>
<style>
body{font-family:Arial,Helvetica,sans-serif;margin:28px;background:#f5f7fb;color:#222;}
h1{color:#12355b;margin-bottom:4px;}h2{color:#12355b;margin-top:26px;border-bottom:2px solid #d8e2ef;padding-bottom:6px;}
.subtitulo{color:#555;margin-top:0;margin-bottom:20px;}
table{border-collapse:collapse;width:100%;background:white;box-shadow:0 2px 8px rgba(0,0,0,.06);border-radius:8px;overflow:hidden;margin-bottom:22px;}
th{background:#12355b;color:white;text-align:left;padding:8px;font-size:12px;}
td{border-bottom:1px solid #e6e9ef;padding:7px;font-size:12px;vertical-align:top;}
tr:nth-child(even) td{background:#f9fbfe;}
.vazio{text-align:center;padding:18px;color:#237a35;font-weight:bold;}
.nota{background:#fff8e5;border-left:6px solid #d49b00;padding:12px 14px;border-radius:8px;margin-bottom:20px;font-size:13px;}
.rodape{color:#666;font-size:12px;margin-top:30px;}
</style>
</head>
<body>
<h1>Inventario de metadados MySQL - RGPH4</h1>
<p class='subtitulo'>Schema: ", escapar_html(mysql_schema), " | Execucao: ", escapar_html(as.character(inicio_metadados_mysql)), "</p>
<div class='nota'>
Este relatorio foi gerado por consultas somente leitura ao INFORMATION_SCHEMA. A senha de conexao nao e gravada nos outputs.
</div>
<h2>Resumo</h2>
<table>
<tr><th>Item</th><th>Valor</th></tr>",
  gerar_linhas_tabela_html(resumo_tabelas_mysql, c("item", "valor")),
"</table>
<h2>Tabelas e views</h2>
<table>
<tr><th>Schema</th><th>Objeto</th><th>Tipo</th><th>Engine</th><th>Linhas estimadas</th><th>Collation</th><th>Comentario</th></tr>",
  gerar_linhas_tabela_html(
    top_tabelas_html,
    c("TABLE_SCHEMA", "TABLE_NAME", "TABLE_TYPE", "ENGINE", "TABLE_ROWS", "TABLE_COLLATION", "TABLE_COMMENT"),
    "Nenhuma tabela/view encontrada."
  ),
"</table>
<h2>Resumo de colunas por tipo</h2>
<table>
<tr><th>Tipo</th><th>Quantidade de colunas</th></tr>",
  gerar_linhas_tabela_html(
    resumo_colunas_por_tipo_mysql,
    c("DATA_TYPE", "qtd_colunas"),
    "Nenhum tipo encontrado."
  ),
"</table>
<h2>Amostra de colunas</h2>
<table>
<tr><th>Tabela</th><th>Tipo objeto</th><th>Ordem</th><th>Coluna</th><th>Tipo SQL</th><th>Nulo?</th><th>Chave</th><th>Extra</th></tr>",
  gerar_linhas_tabela_html(
    top_colunas_html,
    c("TABLE_NAME", "TABLE_TYPE", "ORDINAL_POSITION", "COLUMN_NAME", "COLUMN_TYPE", "IS_NULLABLE", "COLUMN_KEY", "EXTRA"),
    "Nenhuma coluna encontrada."
  ),
"</table>
<h2>Arquivos gerados</h2>
<table>
<tr><th>Produto</th><th>Arquivo local</th></tr>
<tr><td>Tabelas e views</td><td>", escapar_html(arquivo_tabelas), "</td></tr>
<tr><td>Colunas</td><td>", escapar_html(arquivo_colunas), "</td></tr>
<tr><td>Chaves</td><td>", escapar_html(arquivo_chaves), "</td></tr>
<tr><td>Indices</td><td>", escapar_html(arquivo_indices), "</td></tr>
<tr><td>Views</td><td>", escapar_html(arquivo_views), "</td></tr>
<tr><td>Resumo</td><td>", escapar_html(arquivo_resumo), "</td></tr>
<tr><td>Colunas texto</td><td>", escapar_html(arquivo_texto), "</td></tr>
</table>
<p class='rodape'>Relatorio gerado por 200_extrair_metadados_mysql.R.</p>
</body>
</html>"
)

writeLines(html, arquivo_html, useBytes = TRUE)

mensagem("Inventario MySQL concluido.")
mensagem("Metadados de colunas:", arquivo_colunas)
mensagem("Relatorio HTML:", arquivo_html)
