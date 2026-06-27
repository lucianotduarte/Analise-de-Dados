# ============================================================
# 03_ler_dados_brutos.R
# RGPH4 - Leitura padronizada das bases brutas diretamente do MySQL
# ============================================================
# Este script substitui a leitura de CSVs pela leitura das tabelas originais
# no banco MySQL do SAR.
#
# Deve ser executado depois de:
#   01_configuracao.R
#   02_ler_dicionario.R
#
# Objetos principais criados:
#   edificio
#   alojamento
#   agregado
#   individuo
#   agregado_emigracao
#   agregado_mortalidade
#   bases
#   relatorio_arquivos
#   relatorio_leitura_bases
#   relatorio_estrutura_bases
#   relatorio_variaveis_ausentes
#   relatorio_variaveis_extras
#
# Observação:
# - A leitura usa os tipos definidos em dic_variaveis, criado no script 02.
# - tipo N -> numeric
# - tipo A -> character
# - variáveis não previstas no dicionário mantêm o tipo vindo do banco.
# ============================================================


# ------------------------------------------------------------
# 1. Pacotes necessários
# ------------------------------------------------------------

library(DBI)
library(RMySQL)
library(dplyr)
library(stringr)
library(readr)


# ------------------------------------------------------------
# 2. Verificações iniciais
# ------------------------------------------------------------

if (!exists("modulos_esperados")) {
  modulos_esperados <- c(
    "edificio",
    "alojamento",
    "agregado",
    "individuo",
    "agregado_emigracao",
    "agregado_mortalidade"
  )
}

if (!exists("pasta_resumos")) {
  stop("Objeto 'pasta_resumos' não existe. Execute antes o script 01_configuracao.R.")
}

if (!exists("pasta_relatorios")) {
  stop("Objeto 'pasta_relatorios' não existe. Execute antes o script 01_configuracao.R.")
}

if (!exists("id_execucao")) {
  stop("Objeto 'id_execucao' não existe. Execute antes o script 01_configuracao.R.")
}

if (!exists("data_hora_execucao")) {
  data_hora_execucao <- Sys.time()
}

if (!exists("dic_variaveis")) {
  stop("Objeto 'dic_variaveis' não existe. Execute antes o script 02_ler_dicionario.R.")
}

if (!exists("opcoes_execucao")) {
  opcoes_execucao <- list(
    parar_se_arquivo_faltando = FALSE,
    converter_vazios_para_na = FALSE,
    mostrar_mensagens_console = TRUE
  )
}

if (!dir.exists(pasta_resumos)) {
  dir.create(pasta_resumos, recursive = TRUE, showWarnings = FALSE)
}

if (!dir.exists(pasta_relatorios)) {
  dir.create(pasta_relatorios, recursive = TRUE, showWarnings = FALSE)
}

# Pasta para gravar as bases RDS usadas pelos scripts seguintes.
if (!exists("pasta_bases_validacao")) {
  pasta_bases_validacao <- "C:/Users/AI-TIC--03/Documents/Guine Buissau/Análise de dados/output_validacao_rgph4/bases_validacao"
}

if (!dir.exists(pasta_bases_validacao)) {
  dir.create(pasta_bases_validacao, recursive = TRUE, showWarnings = FALSE)
}


# ------------------------------------------------------------
# 3. Conexão MySQL
# ------------------------------------------------------------

conexao <- dbConnect(
  MySQL(),
  user = Sys.getenv("RGPH_MYSQL_USER", "ruser"),
  password = {
    senha <- Sys.getenv("RGPH_MYSQL_PASSWORD", unset = "")
    if (!nzchar(senha)) stop("Defina RGPH_MYSQL_PASSWORD antes de conectar ao MySQL.", call. = FALSE)
    senha
  },
  dbname = Sys.getenv("RGPH_MYSQL_DB", "gbrgphsar"),
  port = as.integer(Sys.getenv("RGPH_MYSQL_PORT", "3306")),
  host = Sys.getenv("RGPH_MYSQL_HOST", "192.168.1.158")
)

on.exit({
  try(DBI::dbDisconnect(conexao), silent = TRUE)
}, add = TRUE)

# Garante melhor tratamento de acentuação quando o servidor permitir.
try(DBI::dbExecute(conexao, "SET NAMES utf8mb4"), silent = TRUE)


# ------------------------------------------------------------
# 4. Tabelas SQL esperadas
# ------------------------------------------------------------
# Ajuste aqui se o nome físico da tabela no MySQL for diferente.

tabelas_sql_candidatas <- list(
  edificio = c("edificio", "rgphgb_edificio"),
  alojamento = c("alojamento", "rgphgb_alojamento"),
  agregado = c("agregado", "rgphgb_agregado"),
  individuo = c("individuo", "rgphgb_individuo"),
  agregado_emigracao = c(
    "agregado_emigracao",
    "emigracao_internacional",
    "emigracao",
    "rgphgb_agregado_emigracao",
    "rgphgb_emigracao"
  ),
  agregado_mortalidade = c(
    "agregado_mortalidade",
    "mortalidade",
    "rgphgb_agregado_mortalidade",
    "rgphgb_mortalidade"
  )
)

# Se o usuário já tiver criado um objeto tabelas_sql, ele prevalece.
# Exemplo:
# tabelas_sql <- list(individuo = "minha_tabela_individuo")
if (exists("tabelas_sql")) {
  for (nm in names(tabelas_sql)) {
    tabelas_sql_candidatas[[nm]] <- as.character(tabelas_sql[[nm]])
  }
}


# ------------------------------------------------------------
# 5. Funções auxiliares
# ------------------------------------------------------------

padronizar_nomes_colunas <- function(df) {
  names(df) <- trimws(names(df))
  names(df) <- toupper(names(df))
  df
}

normalizar_texto <- function(x) {
  x <- as.character(x)
  x <- iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT")
  x <- tolower(x)
  x <- gsub("[^a-z0-9]+", "_", x)
  x <- gsub("^_+|_+$", "", x)
  x
}

resolver_tabela_sql <- function(conexao, candidatos) {
  tabelas_banco <- DBI::dbListTables(conexao)

  for (cand in candidatos) {
    if (cand %in% tabelas_banco) {
      return(cand)
    }
  }

  # fallback case-insensitive
  tabelas_norm <- tolower(tabelas_banco)
  for (cand in candidatos) {
    idx <- which(tabelas_norm == tolower(cand))
    if (length(idx) > 0) {
      return(tabelas_banco[idx[1]])
    }
  }

  NA_character_
}

ler_tabela_mysql_rgph4 <- function(conexao, tabela_sql) {
  tabela_sql_quoted <- DBI::dbQuoteIdentifier(conexao, tabela_sql)

  base <- DBI::dbGetQuery(
    conexao,
    paste0("SELECT * FROM ", tabela_sql_quoted)
  )

  base <- as_tibble(base)
  base <- padronizar_nomes_colunas(base)

  # Remove espaços laterais somente em variáveis character.
  base <- base %>%
    mutate(across(where(is.character), ~ trimws(.x)))

  base
}

obter_dic_modulo <- function(nome_modulo) {

  dic_temp <- dic_variaveis %>%
    mutate(
      variavel = toupper(trimws(as.character(variavel))),
      tipo = toupper(trimws(as.character(tipo)))
    ) %>%
    filter(!is.na(variavel), variavel != "")

  if (!"modulo" %in% names(dic_temp)) {
    return(dic_temp)
  }

  sinonimos <- list(
    edificio = c("edificio", "edificio_estrutura", "estrutura"),
    alojamento = c("alojamento"),
    agregado = c("agregado", "agregado_familiar"),
    individuo = c("individuo", "individuo_familiar", "individuo_agregado", "listagem", "agregado_listagem"),
    agregado_emigracao = c("agregado_emigracao", "emigracao", "emigracao_internacional"),
    agregado_mortalidade = c("agregado_mortalidade", "mortalidade")
  )

  candidatos <- sinonimos[[nome_modulo]]
  if (is.null(candidatos)) {
    candidatos <- nome_modulo
  }

  candidatos <- normalizar_texto(candidatos)

  dic_filtrado <- dic_temp %>%
    mutate(modulo_norm = normalizar_texto(modulo)) %>%
    filter(modulo_norm %in% candidatos)

  # Se a filtragem por módulo falhar, usa o dicionário completo.
  if (nrow(dic_filtrado) == 0) {
    return(dic_temp)
  }

  dic_filtrado
}

aplicar_tipos_dicionario <- function(df, nome_modulo) {

  df <- padronizar_nomes_colunas(df)

  dic_modulo <- obter_dic_modulo(nome_modulo)

  if (nrow(dic_modulo) == 0) {
    return(df)
  }

  for (i in seq_len(nrow(dic_modulo))) {

    var <- dic_modulo$variavel[i]
    tipo <- dic_modulo$tipo[i]

    if (!var %in% names(df)) {
      next
    }

    if (tipo == "N") {
      # Converte para numeric. Aceita vírgula decimal e ponto como separador de milhar.
      if (!is.numeric(df[[var]])) {
        x <- as.character(df[[var]])
        x <- trimws(x)
        x[x == ""] <- NA_character_
        x <- gsub("\\.", "", x)
        x <- gsub(",", ".", x)
        df[[var]] <- suppressWarnings(as.numeric(x))
      }

    } else if (tipo == "A") {
      # Mantém como texto.
      df[[var]] <- trimws(as.character(df[[var]]))
    }
  }

  df
}

obter_variaveis_esperadas <- function(nome_tabela) {

  if (!exists("dic_variaveis")) {
    return(character(0))
  }

  dic_temp <- obter_dic_modulo(nome_tabela) %>%
    mutate(variavel = toupper(trimws(as.character(variavel))))

  vars <- dic_temp %>%
    pull(variavel) %>%
    unique()

  vars
}

campo_vazio <- function(x) {
  is.na(x) | trimws(as.character(x)) == ""
}


# ------------------------------------------------------------
# 6. Verificar existência das tabelas SQL
# ------------------------------------------------------------

relatorio_arquivos <- data.frame()

for (nome_modulo in names(tabelas_sql_candidatas)) {

  candidatos <- tabelas_sql_candidatas[[nome_modulo]]
  tabela_encontrada <- resolver_tabela_sql(conexao, candidatos)

  relatorio_arquivos <- bind_rows(
    relatorio_arquivos,
    data.frame(
      modulo = nome_modulo,
      tabela_solicitada = paste(candidatos, collapse = " | "),
      tabela_encontrada = tabela_encontrada,
      caminho = ifelse(
        is.na(tabela_encontrada),
        NA_character_,
        paste0("mysql://192.168.1.158:3306/gbrgphsar.", tabela_encontrada)
      ),
      existe = !is.na(tabela_encontrada),
      stringsAsFactors = FALSE
    )
  )
}

tabelas_faltando <- relatorio_arquivos %>%
  filter(existe == FALSE)

if (nrow(tabelas_faltando) > 0) {
  msg <- paste(
    "Tabelas SQL não encontradas:",
    paste(tabelas_faltando$modulo, collapse = ", ")
  )

  if (isTRUE(opcoes_execucao$parar_se_arquivo_faltando)) {
    stop(msg)
  } else {
    warning(msg)
  }
}


# ------------------------------------------------------------
# 7. Ler as bases diretamente do MySQL
# ------------------------------------------------------------

bases <- list()
relatorio_leitura_bases <- data.frame()

for (nome_modulo in relatorio_arquivos$modulo) {

  linha_modulo <- relatorio_arquivos %>%
    filter(modulo == nome_modulo) %>%
    slice(1)

  tabela_sql <- linha_modulo$tabela_encontrada[1]

  if (!is.na(tabela_sql)) {

    if (isTRUE(opcoes_execucao$mostrar_mensagens_console)) {
      cat("Lendo", nome_modulo, "- tabela SQL:", tabela_sql, "\n")
    }

    base_temp <- ler_tabela_mysql_rgph4(conexao, tabela_sql)
    base_temp <- aplicar_tipos_dicionario(base_temp, nome_modulo)

    # Adicionar nome do módulo de origem.
    base_temp$MODULO_ORIGEM_BASE <- nome_modulo

    bases[[nome_modulo]] <- base_temp

    relatorio_leitura_bases <- bind_rows(
      relatorio_leitura_bases,
      data.frame(
        modulo = nome_modulo,
        caminho = linha_modulo$caminho[1],
        tabela_sql = tabela_sql,
        arquivo_encontrado = TRUE,
        qtd_linhas = nrow(base_temp),
        qtd_colunas = ncol(base_temp),
        stringsAsFactors = FALSE
      )
    )

  } else {

    bases[[nome_modulo]] <- data.frame()

    relatorio_leitura_bases <- bind_rows(
      relatorio_leitura_bases,
      data.frame(
        modulo = nome_modulo,
        caminho = NA_character_,
        tabela_sql = NA_character_,
        arquivo_encontrado = FALSE,
        qtd_linhas = 0,
        qtd_colunas = 0,
        stringsAsFactors = FALSE
      )
    )
  }
}


# ------------------------------------------------------------
# 8. Criar objetos individuais para facilitar uso posterior
# ------------------------------------------------------------

edificio <- bases$edificio
alojamento <- bases$alojamento
agregado <- bases$agregado
individuo <- bases$individuo
agregado_emigracao <- bases$agregado_emigracao
agregado_mortalidade <- bases$agregado_mortalidade


# ------------------------------------------------------------
# 9. Relatório de estrutura das bases lidas
# ------------------------------------------------------------

relatorio_estrutura_bases <- data.frame()

for (nome_modulo in names(bases)) {

  base_temp <- bases[[nome_modulo]]

  if (ncol(base_temp) > 0) {
    temp <- data.frame(
      modulo = nome_modulo,
      variavel = names(base_temp),
      ordem_coluna = seq_along(names(base_temp)),
      classe_r = sapply(base_temp, function(x) paste(class(x), collapse = "|")),
      stringsAsFactors = FALSE
    )
  } else {
    temp <- data.frame(
      modulo = nome_modulo,
      variavel = NA_character_,
      ordem_coluna = NA_integer_,
      classe_r = NA_character_,
      stringsAsFactors = FALSE
    )
  }

  relatorio_estrutura_bases <- bind_rows(relatorio_estrutura_bases, temp)
}


# ------------------------------------------------------------
# 10. Comparar variáveis observadas com variáveis esperadas no dicionário
# ------------------------------------------------------------

relatorio_variaveis_ausentes <- data.frame()
relatorio_variaveis_extras <- data.frame()

for (nome_modulo in names(bases)) {

  base_temp <- bases[[nome_modulo]]
  vars_observadas <- names(base_temp)
  vars_esperadas <- obter_variaveis_esperadas(nome_modulo)

  if (length(vars_esperadas) > 0) {

    vars_ausentes <- setdiff(vars_esperadas, vars_observadas)
    vars_extras <- setdiff(vars_observadas, c(vars_esperadas, "MODULO_ORIGEM_BASE"))

    if (length(vars_ausentes) > 0) {
      relatorio_variaveis_ausentes <- bind_rows(
        relatorio_variaveis_ausentes,
        data.frame(
          modulo = nome_modulo,
          variavel = vars_ausentes,
          tipo_alerta = "Variável esperada no dicionário ausente na base SQL",
          stringsAsFactors = FALSE
        )
      )
    }

    if (length(vars_extras) > 0) {
      relatorio_variaveis_extras <- bind_rows(
        relatorio_variaveis_extras,
        data.frame(
          modulo = nome_modulo,
          variavel = vars_extras,
          tipo_alerta = "Variável encontrada na base SQL, mas não prevista no dicionário do módulo",
          stringsAsFactors = FALSE
        )
      )
    }
  }
}

if (nrow(relatorio_variaveis_ausentes) == 0) {
  relatorio_variaveis_ausentes <- data.frame(
    modulo = character(),
    variavel = character(),
    tipo_alerta = character(),
    stringsAsFactors = FALSE
  )
}

if (nrow(relatorio_variaveis_extras) == 0) {
  relatorio_variaveis_extras <- data.frame(
    modulo = character(),
    variavel = character(),
    tipo_alerta = character(),
    stringsAsFactors = FALSE
  )
}


# ------------------------------------------------------------
# 11. Salvar bases RDS para validação
# ------------------------------------------------------------

saveRDS(edificio, file.path(pasta_bases_validacao, "edificio_validacao.rds"))
saveRDS(alojamento, file.path(pasta_bases_validacao, "alojamento_validacao.rds"))
saveRDS(agregado, file.path(pasta_bases_validacao, "agregado_validacao.rds"))
saveRDS(individuo, file.path(pasta_bases_validacao, "individuo_validacao.rds"))
saveRDS(agregado_emigracao, file.path(pasta_bases_validacao, "agregado_emigracao_validacao.rds"))
saveRDS(agregado_mortalidade, file.path(pasta_bases_validacao, "agregado_mortalidade_validacao.rds"))

saveRDS(
  bases,
  file.path(pasta_bases_validacao, paste0("bases_validacao.rds"))
)


# ------------------------------------------------------------
# 12. Salvar relatórios de leitura e estrutura
# ------------------------------------------------------------

arquivo_relatorio_leitura <- file.path(
  pasta_resumos,
  paste0("relatorio_leitura_bases.csv")
)

arquivo_relatorio_estrutura <- file.path(
  pasta_resumos,
  paste0("relatorio_estrutura_bases.csv")
)

arquivo_variaveis_ausentes <- file.path(
  pasta_resumos,
  paste0("relatorio_variaveis_ausentes.csv")
)

arquivo_variaveis_extras <- file.path(
  pasta_resumos,
  paste0("relatorio_variaveis_extras.csv")
)

arquivo_relatorio_arquivos <- file.path(
  pasta_resumos,
  paste0("relatorio_tabelas_sql_entrada.csv")
)

arquivo_html_leitura_bases <- file.path(
  pasta_relatorios,
  paste0("relatorio_leitura_bases.html")
)

write_csv2(relatorio_arquivos, arquivo_relatorio_arquivos)
write_csv2(relatorio_leitura_bases, arquivo_relatorio_leitura)
write_csv2(relatorio_estrutura_bases, arquivo_relatorio_estrutura)
write_csv2(relatorio_variaveis_ausentes, arquivo_variaveis_ausentes)
write_csv2(relatorio_variaveis_extras, arquivo_variaveis_extras)


# ------------------------------------------------------------
# 13. Gerar relatório HTML da leitura das bases SQL
# ------------------------------------------------------------

escapar_html <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  x
}

gerar_linhas_tabela <- function(df, colunas, mensagem_vazia = "Nenhum registro encontrado.") {
  if (nrow(df) == 0) {
    return(paste0(
      "<tr><td colspan='", length(colunas), "' class='sem-registros'>",
      mensagem_vazia,
      "</td></tr>"
    ))
  }

  linhas <- apply(df[, colunas, drop = FALSE], 1, function(linha) {
    celulas <- paste0("<td>", escapar_html(linha), "</td>", collapse = "")
    paste0("<tr>", celulas, "</tr>")
  })

  paste(linhas, collapse = "\n")
}

total_arquivos_esperados <- nrow(relatorio_arquivos)
total_arquivos_encontrados <- sum(relatorio_arquivos$existe, na.rm = TRUE)
total_linhas_lidas <- sum(relatorio_leitura_bases$qtd_linhas, na.rm = TRUE)
total_colunas_lidas <- sum(relatorio_leitura_bases$qtd_colunas, na.rm = TRUE)
total_variaveis_ausentes <- nrow(relatorio_variaveis_ausentes)
total_variaveis_extras <- nrow(relatorio_variaveis_extras)

limite_estrutura_html <- 1000
relatorio_estrutura_bases_html <- head(relatorio_estrutura_bases, limite_estrutura_html)

html_leitura_bases <- paste0(
  "<!DOCTYPE html>
<html lang='pt'>
<head>
<meta charset='UTF-8'>
<title>Relatório de Leitura das Bases SQL - RGPH4</title>
<style>
  body { font-family: Arial, Helvetica, sans-serif; margin: 28px; background-color: #f5f7fb; color: #222; }
  h1 { color: #12355b; margin-bottom: 4px; }
  h2 { color: #12355b; margin-top: 28px; border-bottom: 2px solid #d8e2ef; padding-bottom: 6px; }
  .subtitulo { color: #555; margin-top: 0; margin-bottom: 22px; }
  .cards { display: flex; gap: 14px; flex-wrap: wrap; margin-bottom: 20px; }
  .card { background: white; border-radius: 10px; padding: 16px 18px; box-shadow: 0 2px 8px rgba(0,0,0,0.08); min-width: 180px; border-left: 6px solid #2f5f98; }
  .card.alerta { border-left-color: #b8860b; }
  .card.problema { border-left-color: #b00020; }
  .card .numero { font-size: 28px; font-weight: bold; color: #12355b; }
  .card .rotulo { font-size: 13px; color: #666; margin-top: 4px; }
  table { border-collapse: collapse; width: 100%; background: white; box-shadow: 0 2px 8px rgba(0,0,0,0.06); border-radius: 8px; overflow: hidden; margin-bottom: 24px; }
  th { background: #12355b; color: white; text-align: left; padding: 9px; font-size: 13px; }
  td { border-bottom: 1px solid #e6e9ef; padding: 8px; font-size: 12px; vertical-align: top; }
  tr:nth-child(even) td { background: #f9fbfe; }
  .sem-registros { text-align: center; padding: 18px; color: #237a35; font-weight: bold; }
  .nota { background: #fff8e5; border-left: 6px solid #d49b00; padding: 12px 14px; border-radius: 8px; margin-bottom: 20px; font-size: 13px; }
  .rodape { color: #666; font-size: 12px; margin-top: 30px; }
</style>
</head>
<body>

<h1>Relatório de Leitura das Bases SQL - RGPH4</h1>
<p class='subtitulo'>Execução: ", escapar_html(as.character(data_hora_execucao)), " | ID: ", escapar_html(id_execucao), "</p>

<div class='cards'>
  <div class='card'><div class='numero'>", total_arquivos_esperados, "</div><div class='rotulo'>Tabelas esperadas</div></div>
  <div class='card'><div class='numero'>", total_arquivos_encontrados, "</div><div class='rotulo'>Tabelas encontradas</div></div>
  <div class='card'><div class='numero'>", total_linhas_lidas, "</div><div class='rotulo'>Linhas lidas</div></div>
  <div class='card'><div class='numero'>", total_colunas_lidas, "</div><div class='rotulo'>Colunas lidas</div></div>
  <div class='card problema'><div class='numero'>", total_variaveis_ausentes, "</div><div class='rotulo'>Variáveis ausentes</div></div>
  <div class='card alerta'><div class='numero'>", total_variaveis_extras, "</div><div class='rotulo'>Variáveis extras</div></div>
</div>

<div class='nota'>
As bases foram lidas diretamente do MySQL. Os tipos das variáveis foram ajustados com base no dicionário carregado pelo script 02.
</div>

<h2>Tabelas de entrada</h2>
<table>
  <tr><th>Módulo</th><th>Tabelas candidatas</th><th>Tabela encontrada</th><th>Conexão</th><th>Existe</th></tr>
  ", gerar_linhas_tabela(relatorio_arquivos, c("modulo", "tabela_solicitada", "tabela_encontrada", "caminho", "existe")), "
</table>

<h2>Resumo da leitura das bases</h2>
<table>
  <tr><th>Módulo</th><th>Conexão</th><th>Tabela SQL</th><th>Tabela encontrada</th><th>Linhas</th><th>Colunas</th></tr>
  ", gerar_linhas_tabela(relatorio_leitura_bases, c("modulo", "caminho", "tabela_sql", "arquivo_encontrado", "qtd_linhas", "qtd_colunas")), "
</table>

<h2>Variáveis esperadas ausentes</h2>
<table>
  <tr><th>Módulo</th><th>Variável</th><th>Tipo de alerta</th></tr>
  ", gerar_linhas_tabela(relatorio_variaveis_ausentes, c("modulo", "variavel", "tipo_alerta"), "Nenhuma variável esperada ausente."), "
</table>

<h2>Variáveis extras encontradas</h2>
<table>
  <tr><th>Módulo</th><th>Variável</th><th>Tipo de alerta</th></tr>
  ", gerar_linhas_tabela(relatorio_variaveis_extras, c("modulo", "variavel", "tipo_alerta"), "Nenhuma variável extra encontrada."), "
</table>

<h2>Estrutura das bases</h2>
<p class='subtitulo'>Mostrando no máximo ", limite_estrutura_html, " linhas.</p>
<table>
  <tr><th>Módulo</th><th>Variável</th><th>Ordem da coluna</th><th>Classe R</th></tr>
  ", gerar_linhas_tabela(relatorio_estrutura_bases_html, c("modulo", "variavel", "ordem_coluna", "classe_r")), "
</table>

<p class='rodape'>
Bases RDS gravadas em:<br>
", escapar_html(pasta_bases_validacao), "<br><br>
Relatórios CSV gravados em:<br>
", escapar_html(pasta_resumos), "<br><br>
Relatório HTML: ", escapar_html(arquivo_html_leitura_bases), "
</p>

</body>
</html>"
)

writeLines(html_leitura_bases, arquivo_html_leitura_bases, useBytes = TRUE)


# ------------------------------------------------------------
# 14. Mensagem final
# ------------------------------------------------------------

if (isTRUE(opcoes_execucao$mostrar_mensagens_console)) {
  cat("============================================================\n")
  cat("Bases SQL lidas com sucesso\n")
  cat("ID da execução nos arquivos:", id_execucao, "\n")
  cat("Resumo da leitura:\n")
  print(relatorio_leitura_bases)
  cat("\nBases RDS de validação gravadas em:", pasta_bases_validacao, "\n")
  cat("Relatórios CSV de leitura gravados em:", pasta_resumos, "\n")
  cat("Relatório HTML de leitura:", arquivo_html_leitura_bases, "\n")
  cat("============================================================\n")
}

