# ============================================================
# 03_ler_dados_brutos.R
# RGPH4 - Leitura padronizada das bases CSV
# ============================================================
# Este script lê as tabelas CSV transmitidas/extraídas do servidor
# e prepara as bases para as validações diárias.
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
# Observação metodológica importante:
# - Os campos vazios NÃO são transformados em NA nesta etapa.
# - A distinção entre campo vazio, NA técnico, salto legítimo,
#   não aplicabilidade e falta real de informação será feita
#   posteriormente, no momento das regras de validação, considerando
#   o fluxo do XML.
#
# Regra de saída:
# - As pastas são fixas: resumos, falhas e relatorios.
# - O identificador da execução, id_execucao, entra no nome dos
#   arquivos para evitar sobrescrever resultados anteriores.
# ============================================================


# ------------------------------------------------------------
# 1. Pacotes necessários
# ------------------------------------------------------------

library(readr)
library(dplyr)
library(stringr)


# ------------------------------------------------------------
# 2. Verificações iniciais
# ------------------------------------------------------------

if (!exists("arquivos_csv")) {
  stop("Objeto 'arquivos_csv' não existe. Execute antes o script 01_configuracao.R.")
}

if (!exists("modulos_esperados")) {
  stop("Objeto 'modulos_esperados' não existe. Execute antes o script 01_configuracao.R.")
}

if (!exists("pasta_resumos")) {
  stop("Objeto 'pasta_resumos' não existe. Execute antes o script 01_configuracao.R.")
}

if (!exists("id_execucao")) {
  stop("Objeto 'id_execucao' não existe. Execute antes o script 01_configuracao.R.")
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

if (!exists("pasta_relatorios")) {
  stop("Objeto 'pasta_relatorios' não existe. Execute antes o script 01_configuracao.R.")
}

if (!dir.exists(pasta_relatorios)) {
  dir.create(pasta_relatorios, recursive = TRUE, showWarnings = FALSE)
}


# ------------------------------------------------------------
# 3. Funções auxiliares da leitura
# ------------------------------------------------------------

# Função para padronizar nomes de colunas.
# Mantém os nomes em maiúsculas, sem espaços laterais.
padronizar_nomes_colunas <- function(df) {
  names(df) <- trimws(names(df))
  names(df) <- toupper(names(df))
  return(df)
}

# Função para padronizar campos texto.
# - converte tudo para character
# - remove espaços no início/fim
# - NÃO transforma campos vazios em NA nesta etapa
#
# Justificativa:
# Campo vazio pode significar salto legítimo, ausência de informação,
# não aplicabilidade, falha de preenchimento ou falha de transmissão.
# Essa interpretação depende do fluxo do XML e deve ser feita apenas
# nos scripts de validação.
padronizar_campos_texto <- function(df) {
  df <- df %>%
    mutate(across(everything(), as.character)) %>%
    mutate(across(everything(), ~ trimws(.x)))
  
  return(df)
}

# Função para montar os tipos de leitura conforme o dicionário lido no script 02.
# Regra:
#   tipo N -> numérico
#   tipo A -> alfanumérico/texto
#   variáveis não encontradas no dicionário -> texto
montar_col_types_dicionario <- function(dic_variaveis, nome_modulo = NULL) {

  if (is.null(dic_variaveis) || !inherits(dic_variaveis, "data.frame")) {
    stop("O objeto dic_variaveis não existe ou não é uma tabela. Execute antes o script 02_ler_dicionario.R.")
  }

  if (!all(c("variavel", "tipo") %in% names(dic_variaveis))) {
    stop("dic_variaveis deve conter, no mínimo, as colunas 'variavel' e 'tipo'.")
  }

  dic_temp <- dic_variaveis %>%
    mutate(
      variavel = toupper(trimws(as.character(variavel))),
      tipo = toupper(trimws(as.character(tipo)))
    ) %>%
    filter(!is.na(variavel), variavel != "")

  # Se houver informação de módulo, tenta restringir ao módulo da base em leitura.
  # Caso não encontre nenhuma variável para o módulo, usa o dicionário completo.
  if (!is.null(nome_modulo) && "modulo" %in% names(dic_temp)) {
    modulo_norm_local <- function(x) {
      x <- as.character(x)
      x <- iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT")
      x <- tolower(x)
      x <- gsub("[^a-z0-9]+", "_", x)
      x <- gsub("^_+|_+$", "", x)
      x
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
    if (is.null(candidatos)) candidatos <- nome_modulo

    dic_modulo <- dic_temp %>%
      mutate(modulo_norm = modulo_norm_local(modulo)) %>%
      filter(modulo_norm %in% modulo_norm_local(candidatos))

    if (nrow(dic_modulo) > 0) {
      dic_temp <- dic_modulo
    }
  }

  tipos <- dic_temp %>%
    distinct(variavel, .keep_all = TRUE) %>%
    mutate(
      col_type = case_when(
        tipo == "N" ~ list(readr::col_double()),
        tipo == "A" ~ list(readr::col_character()),
        TRUE ~ list(readr::col_character())
      )
    )

  readr::cols(
    .default = readr::col_character(),
    !!!setNames(tipos$col_type, tipos$variavel)
  )
}

# Função de leitura robusta de CSV usando os tipos do dicionário.
ler_csv_rgph4 <- function(caminho, dic_variaveis, nome_modulo = NULL) {

  colunas_tipos <- montar_col_types_dicionario(
    dic_variaveis = dic_variaveis,
    nome_modulo = nome_modulo
  )

  base <- readr::read_csv2(
    file = caminho,
    col_types = colunas_tipos,
    locale = readr::locale(encoding = "UTF-8"),
    show_col_types = FALSE
  )

  base <- padronizar_nomes_colunas(base)

  return(base)
}

# Função para normalizar textos e comparar nomes de módulos.
normalizar_texto <- function(x) {
  x <- as.character(x)
  x <- iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT")
  x <- tolower(x)
  x <- gsub("[^a-z0-9]+", "_", x)
  x <- gsub("^_+|_+$", "", x)
  return(x)
}

# Função para obter variáveis esperadas no dicionário para uma tabela.
obter_variaveis_esperadas <- function(nome_tabela) {
  
  if (!exists("dic_variaveis")) {
    return(character(0))
  }
  
  dic_temp <- dic_variaveis %>%
    mutate(
      modulo_norm = normalizar_texto(modulo),
      variavel = toupper(trimws(variavel))
    )
  
  # Sinônimos possíveis entre nome do arquivo e módulo do dicionário.
  # A listagem de indivíduos está mergeada em individuo.csv.
  sinonimos <- list(
    edificio = c("edificio", "edificio_estrutura", "estrutura"),
    alojamento = c("alojamento"),
    agregado = c("agregado", "agregado_familiar"),
    individuo = c("individuo", "individuo_familiar", "individuo_agregado", "listagem", "agregado_listagem"),
    agregado_emigracao = c("agregado_emigracao", "emigracao", "emigracao_internacional"),
    agregado_mortalidade = c("agregado_mortalidade", "mortalidade")
  )
  
  candidatos <- sinonimos[[nome_tabela]]
  
  if (is.null(candidatos)) {
    candidatos <- nome_tabela
  }
  
  candidatos <- normalizar_texto(candidatos)
  
  vars <- dic_temp %>%
    filter(modulo_norm %in% candidatos) %>%
    pull(variavel) %>%
    unique()
  
  return(vars)
}

# Função auxiliar para uso futuro nas validações.
# Ela apenas testa se um campo está sem conteúdo.
# Não altera os dados originais.
campo_vazio <- function(x) {
  is.na(x) | trimws(as.character(x)) == ""
}


# ------------------------------------------------------------
# 4. Verificar existência dos arquivos
# ------------------------------------------------------------

relatorio_arquivos <- data.frame(
  modulo = names(arquivos_csv),
  caminho = unlist(arquivos_csv),
  existe = file.exists(unlist(arquivos_csv)),
  stringsAsFactors = FALSE
)

arquivos_faltando <- relatorio_arquivos %>%
  filter(existe == FALSE)

if (nrow(arquivos_faltando) > 0) {
  msg <- paste(
    "Arquivos CSV não encontrados:",
    paste(arquivos_faltando$modulo, collapse = ", ")
  )
  
  if (isTRUE(opcoes_execucao$parar_se_arquivo_faltando)) {
    stop(msg)
  } else {
    warning(msg)
  }
}


# ------------------------------------------------------------
# 5. Ler as bases CSV
# ------------------------------------------------------------

bases <- list()
relatorio_leitura_bases <- data.frame()

for (nome_modulo in names(arquivos_csv)) {
  
  caminho <- arquivos_csv[[nome_modulo]]
  
  if (file.exists(caminho)) {
    
    if (isTRUE(opcoes_execucao$mostrar_mensagens_console)) {
      cat("Lendo", nome_modulo, "-", caminho, "\n")
    }
    
    base_temp <- ler_csv_rgph4(caminho, dic_variaveis, nome_modulo)
    
    # Adicionar nome do módulo de origem.
    base_temp$MODULO_ORIGEM_BASE <- nome_modulo
    
    bases[[nome_modulo]] <- base_temp
    
    relatorio_leitura_bases <- bind_rows(
      relatorio_leitura_bases,
      data.frame(
        modulo = nome_modulo,
        caminho = caminho,
        arquivo_encontrado = TRUE,
        qtd_linhas = nrow(base_temp),
        qtd_colunas = ncol(base_temp),
        stringsAsFactors = FALSE
      )
    )
    
  } else {
    
    # Se o arquivo não existir, cria base vazia para evitar erro nos scripts seguintes.
    bases[[nome_modulo]] <- data.frame()
    
    relatorio_leitura_bases <- bind_rows(
      relatorio_leitura_bases,
      data.frame(
        modulo = nome_modulo,
        caminho = caminho,
        arquivo_encontrado = FALSE,
        qtd_linhas = 0,
        qtd_colunas = 0,
        stringsAsFactors = FALSE
      )
    )
  }
}


# ------------------------------------------------------------
# 6. Criar objetos individuais para facilitar uso posterior
# ------------------------------------------------------------

edificio <- bases$edificio
alojamento <- bases$alojamento
agregado <- bases$agregado
individuo <- bases$individuo
agregado_emigracao <- bases$agregado_emigracao
agregado_mortalidade <- bases$agregado_mortalidade


# ------------------------------------------------------------
# 7. Relatório de estrutura das bases lidas
# ------------------------------------------------------------

relatorio_estrutura_bases <- data.frame()

for (nome_modulo in names(bases)) {
  
  base_temp <- bases[[nome_modulo]]
  
  if (ncol(base_temp) > 0) {
    temp <- data.frame(
      modulo = nome_modulo,
      variavel = names(base_temp),
      ordem_coluna = seq_along(names(base_temp)),
      stringsAsFactors = FALSE
    )
  } else {
    temp <- data.frame(
      modulo = nome_modulo,
      variavel = NA_character_,
      ordem_coluna = NA_integer_,
      stringsAsFactors = FALSE
    )
  }
  
  relatorio_estrutura_bases <- bind_rows(relatorio_estrutura_bases, temp)
}


# ------------------------------------------------------------
# 8. Comparar variáveis observadas com variáveis esperadas no dicionário
# ------------------------------------------------------------
# Esta comparação é uma auditoria estrutural inicial.
# Nem toda diferença é erro, porque algumas bases podem conter variáveis
# técnicas do servidor, versões, timestamps, identificadores etc.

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
          tipo_alerta = "Variável esperada no dicionário ausente na base",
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
          tipo_alerta = "Variável encontrada na base, mas não prevista no dicionário do módulo",
          stringsAsFactors = FALSE
        )
      )
    }
  }
}

# Se não houver ausentes/extras, criar data.frames vazios com colunas padronizadas.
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
# 9. Salvar relatórios de leitura e estrutura
# ------------------------------------------------------------
# Todos os arquivos recebem id_execucao no nome para evitar sobrescrita.

arquivo_relatorio_leitura <- file.path(
  pasta_resumos,
  paste0("relatorio_leitura_bases_", id_execucao, ".csv")
)

arquivo_relatorio_estrutura <- file.path(
  pasta_resumos,
  paste0("relatorio_estrutura_bases_", id_execucao, ".csv")
)

arquivo_variaveis_ausentes <- file.path(
  pasta_resumos,
  paste0("relatorio_variaveis_ausentes_", id_execucao, ".csv")
)

arquivo_variaveis_extras <- file.path(
  pasta_resumos,
  paste0("relatorio_variaveis_extras_", id_execucao, ".csv")
)

arquivo_relatorio_arquivos <- file.path(
  pasta_resumos,
  paste0("relatorio_arquivos_entrada_", id_execucao, ".csv")
)

arquivo_html_leitura_bases <- file.path(
  pasta_relatorios,
  paste0("relatorio_leitura_bases_", id_execucao, ".html")
)

write_csv2(relatorio_arquivos, arquivo_relatorio_arquivos)
write_csv2(relatorio_leitura_bases, arquivo_relatorio_leitura)
write_csv2(relatorio_estrutura_bases, arquivo_relatorio_estrutura)
write_csv2(relatorio_variaveis_ausentes, arquivo_variaveis_ausentes)
write_csv2(relatorio_variaveis_extras, arquivo_variaveis_extras)

pasta_bases_validacao <- file.path("C:\\Users\\AI-TIC--03\\Documents\\Guine Buissau\\Análise de dados\\output_validacao_rgph4", "bases_validacao")

if (!dir.exists(pasta_bases_validacao)) {
  dir.create(pasta_bases_validacao, recursive = TRUE, showWarnings = FALSE)
}

saveRDS(edificio, file.path(pasta_bases_validacao, "edificio_validacao.rds"))
saveRDS(alojamento, file.path(pasta_bases_validacao, "alojamento_validacao.rds"))
saveRDS(agregado, file.path(pasta_bases_validacao, "agregado_validacao.rds"))
saveRDS(individuo, file.path(pasta_bases_validacao, "individuo_validacao.rds"))
saveRDS(agregado_mortalidade, file.path(pasta_bases_validacao, "agregado_mortalidade_validacao.rds"))
saveRDS(agregado_emigracao, file.path(pasta_bases_validacao, "agregado_emigracao_validacao.rds"))


# ------------------------------------------------------------
# 9.1 Gerar relatório HTML da leitura das bases
# ------------------------------------------------------------
# Este HTML facilita o acompanhamento visual da leitura das tabelas,
# sem substituir os CSVs, que continuam sendo usados para processamento.

escapar_html <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  return(x)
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
  
  paste(linhas, collapse = "
")
}

# Resumos para cartões do HTML
total_arquivos_esperados <- nrow(relatorio_arquivos)
total_arquivos_encontrados <- sum(relatorio_arquivos$existe, na.rm = TRUE)
total_linhas_lidas <- sum(relatorio_leitura_bases$qtd_linhas, na.rm = TRUE)
total_colunas_lidas <- sum(relatorio_leitura_bases$qtd_colunas, na.rm = TRUE)
total_variaveis_ausentes <- nrow(relatorio_variaveis_ausentes)
total_variaveis_extras <- nrow(relatorio_variaveis_extras)

# Limitar estrutura detalhada para evitar HTML muito grande
limite_estrutura_html <- 1000
relatorio_estrutura_bases_html <- head(relatorio_estrutura_bases, limite_estrutura_html)

html_leitura_bases <- paste0(
  "<!DOCTYPE html>
<html lang='pt'>
<head>
<meta charset='UTF-8'>
<title>Relatório de Leitura das Bases - RGPH4</title>
<style>
  body {
    font-family: Arial, Helvetica, sans-serif;
    margin: 28px;
    background-color: #f5f7fb;
    color: #222;
  }
  h1 {
    color: #12355b;
    margin-bottom: 4px;
  }
  h2 {
    color: #12355b;
    margin-top: 28px;
    border-bottom: 2px solid #d8e2ef;
    padding-bottom: 6px;
  }
  .subtitulo {
    color: #555;
    margin-top: 0;
    margin-bottom: 22px;
  }
  .cards {
    display: flex;
    gap: 14px;
    flex-wrap: wrap;
    margin-bottom: 20px;
  }
  .card {
    background: white;
    border-radius: 10px;
    padding: 16px 18px;
    box-shadow: 0 2px 8px rgba(0,0,0,0.08);
    min-width: 180px;
    border-left: 6px solid #2f5f98;
  }
  .card.alerta { border-left-color: #b8860b; }
  .card.problema { border-left-color: #b00020; }
  .card .numero {
    font-size: 28px;
    font-weight: bold;
    color: #12355b;
  }
  .card .rotulo {
    font-size: 13px;
    color: #666;
    margin-top: 4px;
  }
  table {
    border-collapse: collapse;
    width: 100%;
    background: white;
    box-shadow: 0 2px 8px rgba(0,0,0,0.06);
    border-radius: 8px;
    overflow: hidden;
    margin-bottom: 24px;
  }
  th {
    background: #12355b;
    color: white;
    text-align: left;
    padding: 9px;
    font-size: 13px;
  }
  td {
    border-bottom: 1px solid #e6e9ef;
    padding: 8px;
    font-size: 12px;
    vertical-align: top;
  }
  tr:nth-child(even) td {
    background: #f9fbfe;
  }
  .sem-registros {
    text-align: center;
    padding: 18px;
    color: #237a35;
    font-weight: bold;
  }
  .nota {
    background: #fff8e5;
    border-left: 6px solid #d49b00;
    padding: 12px 14px;
    border-radius: 8px;
    margin-bottom: 20px;
    font-size: 13px;
  }
  .rodape {
    color: #666;
    font-size: 12px;
    margin-top: 30px;
  }
</style>
</head>
<body>

<h1>Relatório de Leitura das Bases - RGPH4</h1>
<p class='subtitulo'>Execução: ", escapar_html(as.character(data_hora_execucao)), " | ID: ", escapar_html(id_execucao), "</p>

<div class='cards'>
  <div class='card'>
    <div class='numero'>", total_arquivos_esperados, "</div>
    <div class='rotulo'>Arquivos esperados</div>
  </div>
  <div class='card'>
    <div class='numero'>", total_arquivos_encontrados, "</div>
    <div class='rotulo'>Arquivos encontrados</div>
  </div>
  <div class='card'>
    <div class='numero'>", total_linhas_lidas, "</div>
    <div class='rotulo'>Linhas lidas</div>
  </div>
  <div class='card'>
    <div class='numero'>", total_colunas_lidas, "</div>
    <div class='rotulo'>Colunas lidas</div>
  </div>
  <div class='card problema'>
    <div class='numero'>", total_variaveis_ausentes, "</div>
    <div class='rotulo'>Variáveis ausentes</div>
  </div>
  <div class='card alerta'>
    <div class='numero'>", total_variaveis_extras, "</div>
    <div class='rotulo'>Variáveis extras</div>
  </div>
</div>

<div class='nota'>
Os campos vazios foram preservados como vieram do servidor. A interpretação de vazio, salto legítimo, não aplicabilidade ou falta de informação será feita apenas nos scripts de validação das regras do XML.
</div>

<h2>Arquivos de entrada</h2>
<table>
  <tr>
    <th>Módulo</th>
    <th>Caminho</th>
    <th>Existe</th>
  </tr>
  ", gerar_linhas_tabela(relatorio_arquivos, c("modulo", "caminho", "existe")), "
</table>

<h2>Resumo da leitura das bases</h2>
<table>
  <tr>
    <th>Módulo</th>
    <th>Caminho</th>
    <th>Arquivo encontrado</th>
    <th>Linhas</th>
    <th>Colunas</th>
  </tr>
  ", gerar_linhas_tabela(relatorio_leitura_bases, c("modulo", "caminho", "arquivo_encontrado", "qtd_linhas", "qtd_colunas")), "
</table>

<h2>Variáveis esperadas ausentes</h2>
<table>
  <tr>
    <th>Módulo</th>
    <th>Variável</th>
    <th>Tipo de alerta</th>
  </tr>
  ", gerar_linhas_tabela(relatorio_variaveis_ausentes, c("modulo", "variavel", "tipo_alerta"), "Nenhuma variável esperada ausente."), "
</table>

<h2>Variáveis extras encontradas</h2>
<table>
  <tr>
    <th>Módulo</th>
    <th>Variável</th>
    <th>Tipo de alerta</th>
  </tr>
  ", gerar_linhas_tabela(relatorio_variaveis_extras, c("modulo", "variavel", "tipo_alerta"), "Nenhuma variável extra encontrada."), "
</table>

<h2>Estrutura das bases</h2>
<p class='subtitulo'>Mostrando no máximo ", limite_estrutura_html, " linhas.</p>
<table>
  <tr>
    <th>Módulo</th>
    <th>Variável</th>
    <th>Ordem da coluna</th>
  </tr>
  ", gerar_linhas_tabela(relatorio_estrutura_bases_html, c("modulo", "variavel", "ordem_coluna")), "
</table>

<p class='rodape'>
Arquivos CSV gerados:<br>
", escapar_html(arquivo_relatorio_arquivos), "<br>
", escapar_html(arquivo_relatorio_leitura), "<br>
", escapar_html(arquivo_relatorio_estrutura), "<br>
", escapar_html(arquivo_variaveis_ausentes), "<br>
", escapar_html(arquivo_variaveis_extras), "<br><br>
Relatório HTML: ", escapar_html(arquivo_html_leitura_bases), "
</p>

</body>
</html>"
)

writeLines(html_leitura_bases, arquivo_html_leitura_bases, useBytes = TRUE)


# ------------------------------------------------------------
# 10. Mensagem final
# ------------------------------------------------------------

if (isTRUE(opcoes_execucao$mostrar_mensagens_console)) {
  cat("============================================================\n")
  cat("Bases CSV lidas com sucesso\n")
  cat("ID da execução nos arquivos:", id_execucao, "\n")
  cat("Resumo da leitura:\n")
  print(relatorio_leitura_bases)
  cat("
Relatórios CSV de leitura gravados em:", pasta_resumos, "
")
  cat("Relatório HTML de leitura:", arquivo_html_leitura_bases, "
")
  cat("============================================================\n")
}
