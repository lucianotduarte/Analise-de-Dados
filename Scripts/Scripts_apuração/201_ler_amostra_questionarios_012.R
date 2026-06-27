# ============================================================
# 201_ler_amostra_questionarios_012.R
# RGPH4 - Amostra das tabelas principais dos questionarios
# ============================================================
# Objetivo:
# - Conectar ao MySQL em modo somente leitura;
# - Ler sempre as primeiras linhas de cada tabela principal dos questionarios,
#   sem filtrar por regiao ou setor;
# - Gravar amostras locais em RDS, RData e CSV auxiliar, sem criar objetos
#   no servidor.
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


# ------------------------------------------------------------
# 1. Parametros
# ------------------------------------------------------------

mysql_host <- Sys.getenv("RGPH_MYSQL_HOST", "192.168.1.158")
mysql_port <- as.integer(Sys.getenv("RGPH_MYSQL_PORT", "3306"))
mysql_db <- Sys.getenv("RGPH_MYSQL_DB", "gbrgphsar")
mysql_user <- Sys.getenv("RGPH_MYSQL_USER", "ruser")
mysql_password <- Sys.getenv("RGPH_MYSQL_PASSWORD", unset = "")
if (!nzchar(mysql_password)) {
  stop("Defina RGPH_MYSQL_PASSWORD antes de conectar ao MySQL.", call. = FALSE)
}

if (!exists("limite_linhas_amostra")) {
  limite_linhas_amostra <- 500
}

tabelas_questionarios <- c(
  "edificio",
  "alojamento",
  "agregado",
  "individuo",
  "agregado_emigracao",
  "agregado_mortalidade"
)

pasta_output_amostra <- file.path(
  normalizePath(file.path(getwd(), "..", ".."), winslash = "/", mustWork = FALSE),
  "Outputs",
  "output_validacao_regras",
  "amostras_questionarios",
  paste0("primeiras_", limite_linhas_amostra, "_linhas")
)

if (!dir.exists(pasta_output_amostra)) {
  dir.create(pasta_output_amostra, recursive = TRUE, showWarnings = FALSE)
}


# ------------------------------------------------------------
# 2. Funcoes auxiliares
# ------------------------------------------------------------

mensagem <- function(...) {
  cat(format(Sys.time(), "[%Y-%m-%d %H:%M:%S]"), ..., "\n")
}

quote_ident_mysql <- function(x) {
  paste0("`", gsub("`", "``", as.character(x), fixed = TRUE), "`")
}

quote_sql_string <- function(x) {
  paste0("'", gsub("'", "''", as.character(x), fixed = TRUE), "'")
}

salvar_csv2 <- function(df, arquivo) {
  if (!dir.exists(dirname(arquivo))) {
    dir.create(dirname(arquivo), recursive = TRUE, showWarnings = FALSE)
  }

  write.csv2(df, arquivo, row.names = FALSE, fileEncoding = "UTF-8", na = "NA")
  arquivo
}

salvar_rds <- function(objeto, arquivo) {
  if (!dir.exists(dirname(arquivo))) {
    dir.create(dirname(arquivo), recursive = TRUE, showWarnings = FALSE)
  }

  saveRDS(objeto, arquivo)
  arquivo
}

consultar_seguro <- function(con, sql, tabela, descricao) {
  tryCatch(
    DBI::dbGetQuery(con, sql),
    error = function(e) {
      data.frame(
        tabela = tabela,
        status = "Erro",
        mensagem = paste(descricao, conditionMessage(e)),
        stringsAsFactors = FALSE
      )
    }
  )
}


# ------------------------------------------------------------
# 3. Pacotes e conexao
# ------------------------------------------------------------

if (!requireNamespace("DBI", quietly = TRUE)) {
  stop("Pacote DBI nao instalado.")
}

if (requireNamespace("RMariaDB", quietly = TRUE)) {
  driver_mysql <- RMariaDB::MariaDB()
  driver_nome <- "RMariaDB"
} else if (requireNamespace("RMySQL", quietly = TRUE)) {
  driver_mysql <- RMySQL::MySQL()
  driver_nome <- "RMySQL"
} else {
  stop("Nenhum driver MySQL encontrado. Instale RMariaDB ou RMySQL.")
}

mensagem("Conectando ao MySQL com driver", driver_nome)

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
# 4. Ler amostras
# ------------------------------------------------------------

resumo_amostra <- data.frame()
amostras_questionarios <- list()

for (tabela in tabelas_questionarios) {
  mensagem("Lendo primeiras", limite_linhas_amostra, "linhas da tabela", tabela)

  tabela_sql <- quote_ident_mysql(tabela)

  sql_amostra <- paste0(
    "SELECT * FROM ", tabela_sql,
    " ORDER BY id LIMIT ", as.integer(limite_linhas_amostra)
  )

  amostra_tabela <- consultar_seguro(con, sql_amostra, tabela, "Falha na amostra:")
  amostras_questionarios[[tabela]] <- amostra_tabela

  resumo_tabela <- data.frame(
    tabela = tabela,
    linhas_amostra = nrow(amostra_tabela),
    colunas_amostra = ncol(amostra_tabela),
    cod_regiao_valores = if ("COD_REGIAO" %in% names(amostra_tabela)) {
      paste(sort(unique(as.character(amostra_tabela[["COD_REGIAO"]]))), collapse = "|")
    } else {
      NA_character_
    },
    cod_setor_valores = if ("COD_SETOR" %in% names(amostra_tabela)) {
      paste(sort(unique(as.character(amostra_tabela[["COD_SETOR"]]))), collapse = "|")
    } else {
      NA_character_
    },
    status_valores = if ("status" %in% names(amostra_tabela)) {
      paste(sort(unique(as.character(amostra_tabela[["status"]]))), collapse = "|")
    } else {
      NA_character_
    },
    stringsAsFactors = FALSE
  )
  resumo_amostra <- rbind(resumo_amostra, resumo_tabela)

  arquivo_rds <- file.path(
    pasta_output_amostra,
    paste0("amostra_", tabela, "_primeiras_", limite_linhas_amostra, ".rds")
  )
  salvar_rds(amostra_tabela, arquivo_rds)

  arquivo_amostra <- file.path(
    pasta_output_amostra,
    paste0("amostra_", tabela, "_primeiras_", limite_linhas_amostra, ".csv")
  )
  salvar_csv2(amostra_tabela, arquivo_amostra)
}

arquivo_resumo <- file.path(
  pasta_output_amostra,
  paste0("resumo_amostra_primeiras_", limite_linhas_amostra, ".csv")
)
salvar_csv2(resumo_amostra, arquivo_resumo)

arquivo_rdata <- file.path(
  pasta_output_amostra,
  paste0("amostras_questionarios_primeiras_", limite_linhas_amostra, ".RData")
)
save(amostras_questionarios, resumo_amostra, file = arquivo_rdata)

mensagem("Amostras concluidas.")
mensagem("Pasta de saida:", pasta_output_amostra)
mensagem("Resumo:", arquivo_resumo)
mensagem("Arquivo RData:", arquivo_rdata)
