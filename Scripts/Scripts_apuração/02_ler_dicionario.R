# ============================================================
# 02_ler_dicionario.R
# RGPH4 - Leitura e preparação do dicionário de dados SAR
# ============================================================
# Este script lê o arquivo SAR RGPH.xlsx e cria os objetos de
# metadados que serão utilizados pelos scripts de leitura,
# auditoria estrutural, validação diária, tabelas, gráficos e
# relatórios HTML.
#
# Deve ser executado depois de:
#   01_configuracao.R
#
# Estrutura esperada do dicionário:
#   id | modulo | variavel | descricao | tamanho | tipo | question | valor | designacao
#
# Objetos principais criados:
#   dic_bruto
#   dic_variaveis
#   dic_categorias
#   dic_modulos
#   lista_variaveis_por_modulo
#   lista_dominios
#   labels_variaveis
#   lista_labels_variaveis
#   labels_categorias
#   lista_labels_categorias
#   obter_label_variavel()
#   obter_label_categoria()
#   relatorio_dicionario
#   alertas_dicionario
#   metadados_variaveis_validacao
#   dicionario_validacao_expandido
#   lista_labels_categorias_expandido
#
# Regra de saída:
# - As pastas são fixas: resumos, falhas e relatorios.
# - O identificador da execução, id_execucao, entra no nome dos
#   arquivos para evitar sobrescrever resultados anteriores.
# ============================================================


# ------------------------------------------------------------
# 1. Pacotes necessários
# ------------------------------------------------------------

library(readxl)
library(dplyr)
library(stringr)
library(readr)


# ------------------------------------------------------------
# 2. Verificações iniciais
# ------------------------------------------------------------

if (!exists("arquivo_dicionario")) {
  stop("Objeto 'arquivo_dicionario' não existe. Execute antes o script 01_configuracao.R.")
}

if (!exists("id_execucao")) {
  stop("Objeto 'id_execucao' não existe. Execute antes o script 01_configuracao.R.")
}

if (!exists("pasta_resumos")) {
  stop("Objeto 'pasta_resumos' não existe. Execute antes o script 01_configuracao.R.")
}

if (!exists("pasta_dicionarios_validacao")) {
  pasta_dicionarios_validacao <- file.path(dirname(pasta_resumos), "dicionarios_validacao")
}

if (!file.exists(arquivo_dicionario)) {
  stop(paste("Arquivo de dicionário não encontrado:", arquivo_dicionario))
}

if (!dir.exists(pasta_resumos)) {
  dir.create(pasta_resumos, recursive = TRUE, showWarnings = FALSE)
}

if (!dir.exists(pasta_dicionarios_validacao)) {
  dir.create(pasta_dicionarios_validacao, recursive = TRUE, showWarnings = FALSE)
}


# ------------------------------------------------------------
# 3. Ler todas as abas do dicionário
# ------------------------------------------------------------
# O SAR pode ter uma ou mais abas. O script lê todas e junta.
# Todas as colunas são lidas como texto para reduzir risco de perda
# de códigos, zeros à esquerda ou transformação automática de valores.

abas_dicionario <- excel_sheets(arquivo_dicionario)

if (length(abas_dicionario) == 0) {
  stop("O arquivo do dicionário não possui abas legíveis.")
}

lista_abas <- list()

for (aba in abas_dicionario) {
  
  temp <- read_excel(
    arquivo_dicionario,
    sheet = aba,
    col_types = "text"
  )
  
  temp$aba_origem <- aba
  lista_abas[[aba]] <- temp
}

dic_bruto <- bind_rows(lista_abas)


# ------------------------------------------------------------
# 4. Padronizar nomes das colunas do dicionário
# ------------------------------------------------------------

names(dic_bruto) <- names(dic_bruto) |>
  trimws() |>
  str_to_lower()


# ------------------------------------------------------------
# 5. Verificar colunas esperadas do dicionário
# ------------------------------------------------------------
# Estrutura informada para o SAR RGPH.xlsx:
# id | modulo | variavel | descricao | tamanho | tipo | question | valor | designacao

colunas_esperadas <- c(
  "id",
  "modulo",
  "variavel",
  "descricao",
  "tamanho",
  "tipo",
  "question",
  "valor",
  "designacao"
)

colunas_faltantes <- setdiff(colunas_esperadas, names(dic_bruto))
colunas_extras <- setdiff(names(dic_bruto), c(colunas_esperadas, "aba_origem"))

if (length(colunas_faltantes) > 0) {
  stop(paste(
    "O dicionário não possui as colunas esperadas:",
    paste(colunas_faltantes, collapse = ", ")
  ))
}

if (length(colunas_extras) == 0) {
  colunas_extras_txt <- "Nenhuma"
} else {
  colunas_extras_txt <- paste(colunas_extras, collapse = "; ")
}

# Manter apenas as colunas esperadas mais a aba de origem.
# Isso evita que colunas auxiliares do Excel interfiram nos scripts seguintes.

dic_bruto <- dic_bruto %>%
  select(all_of(colunas_esperadas), aba_origem)


# ------------------------------------------------------------
# 6. Padronizar conteúdo textual
# ------------------------------------------------------------
# No dicionário, campos vazios podem ser convertidos para NA sem
# prejuízo, pois aqui estamos tratando metadados, não dados coletados.

dic_bruto <- dic_bruto %>%
  mutate(
    across(everything(), as.character),
    across(everything(), ~ trimws(.x)),
    across(everything(), ~ na_if(.x, ""))
  ) %>%
  mutate(
    modulo = str_to_lower(modulo),
    variavel = str_to_upper(variavel),
    tipo = str_to_upper(tipo)
  )


# ------------------------------------------------------------
# 7. Criar dicionário de variáveis
# ------------------------------------------------------------
# Uma linha por variável em cada módulo.
# Remove duplicações geradas por múltiplas categorias da mesma variável.

dic_variaveis <- dic_bruto %>%
  select(
    aba_origem,
    id,
    modulo,
    variavel,
    question,
    descricao,
    tamanho,
    tipo
  ) %>%
  filter(!is.na(variavel)) %>%
  distinct() %>%
  arrange(modulo, variavel)


# ------------------------------------------------------------
# 8. Criar dicionário de categorias/domínios
# ------------------------------------------------------------
# Variáveis com coluna 'valor' preenchida são consideradas categóricas.
# O valor é mantido como texto para preservar códigos.

dic_categorias <- dic_bruto %>%
  filter(!is.na(variavel), !is.na(valor)) %>%
  select(
    modulo,
    variavel,
    question,
    valor,
    designacao
  ) %>%
  distinct() %>%
  arrange(modulo, variavel, valor)


# ------------------------------------------------------------
# 9. Criar lista de módulos encontrados
# ------------------------------------------------------------

dic_modulos <- dic_variaveis %>%
  count(modulo, name = "qtd_variaveis") %>%
  arrange(modulo)


# ------------------------------------------------------------
# 10. Criar lista de variáveis por módulo
# ------------------------------------------------------------

lista_variaveis_por_modulo <- split(
  dic_variaveis$variavel,
  dic_variaveis$modulo
)

for (m in names(lista_variaveis_por_modulo)) {
  lista_variaveis_por_modulo[[m]] <- unique(lista_variaveis_por_modulo[[m]])
}


# ------------------------------------------------------------
# 11. Criar lista de domínios válidos por variável
# ------------------------------------------------------------

lista_dominios <- split(
  dic_categorias$valor,
  dic_categorias$variavel
)

for (v in names(lista_dominios)) {
  lista_dominios[[v]] <- unique(lista_dominios[[v]])
}


# ------------------------------------------------------------
# 12. Criar tabela de variáveis categóricas
# ------------------------------------------------------------

variaveis_categoricas <- dic_categorias %>%
  distinct(modulo, variavel, question) %>%
  left_join(
    dic_variaveis %>% select(modulo, variavel, descricao, tipo),
    by = c("modulo", "variavel")
  ) %>%
  arrange(modulo, variavel)


# ------------------------------------------------------------
# 13. Criar objetos de labels para uso posterior
# ------------------------------------------------------------
# Estes objetos NÃO são aplicados ainda às bases de dados, porque
# as bases CSV serão lidas em script posterior.
# Aqui apenas preparamos os metadados para uso em tabelas,
# gráficos, relatórios HTML e painéis.

labels_variaveis <- dic_variaveis %>%
  filter(!is.na(variavel)) %>%
  group_by(variavel) %>%
  summarise(
    label_variavel = {
      desc <- descricao[!is.na(descricao)]
      if (length(desc) == 0) variavel[1] else desc[1]
    },
    .groups = "drop"
  )

lista_labels_variaveis <- labels_variaveis$label_variavel
names(lista_labels_variaveis) <- labels_variaveis$variavel

labels_categorias <- dic_categorias %>%
  filter(!is.na(variavel), !is.na(valor)) %>%
  mutate(
    valor = as.character(valor),
    designacao = as.character(designacao)
  ) %>%
  distinct(variavel, valor, designacao)

lista_labels_categorias <- split(labels_categorias, labels_categorias$variavel)

for (v in names(lista_labels_categorias)) {
  temp <- lista_labels_categorias[[v]]
  vetor_labels <- temp$designacao
  names(vetor_labels) <- temp$valor
  lista_labels_categorias[[v]] <- vetor_labels
}

# Função simples para recuperar o label de uma variável

obter_label_variavel <- function(nome_variavel) {
  nome_variavel <- str_to_upper(as.character(nome_variavel))
  
  if (nome_variavel %in% names(lista_labels_variaveis)) {
    return(lista_labels_variaveis[[nome_variavel]])
  } else {
    return(nome_variavel)
  }
}

# Função simples para recuperar o label de uma categoria

obter_label_categoria <- function(nome_variavel, valor) {
  nome_variavel <- str_to_upper(as.character(nome_variavel))
  valor <- as.character(valor)
  
  if (nome_variavel %in% names(lista_labels_categorias)) {
    labels_var <- lista_labels_categorias[[nome_variavel]]
    
    if (valor %in% names(labels_var)) {
      return(labels_var[[valor]])
    }
  }
  
  return(valor)
}



# ------------------------------------------------------------
# 14. Criar dicionário expandido de validação
# ------------------------------------------------------------
# O dicionário oficial SAR é preservado. Esta camada operacional
# acrescenta categorias especiais usadas apenas na validação/análise:
#   VALIDO
#   NAO_RESPOSTA
#   NAO_SE_APLICA
#   INVALIDO
#
# Para variáveis categóricas:
#   1 dígito: não resposta = 9; inválido = 8
#   2 dígitos: não resposta = 99; inválido = 98
#   3 dígitos: não resposta = 999; inválido = 998
#   4 dígitos: não resposta = 9999; inválido = 9998
#
# Para variáveis quantitativas:
#   não resposta / não calculado = -1
#   não se aplica = NA
#   inválido = -3

calcular_codigo_nao_resposta <- function(eh_categorica, tipo, tamanho) {
  tamanho <- suppressWarnings(as.integer(tamanho))
  tamanho[is.na(tamanho) | tamanho < 1] <- 1

  ifelse(
    isTRUE(eh_categorica),
    paste0(rep("9", tamanho), collapse = ""),
    ifelse(toupper(as.character(tipo)) == "N", "-1", NA_character_)
  )
}

calcular_codigo_invalido <- function(eh_categorica, tipo, tamanho) {
  tamanho <- suppressWarnings(as.integer(tamanho))
  tamanho[is.na(tamanho) | tamanho < 1] <- 1

  if (isTRUE(eh_categorica)) {
    if (tamanho <= 1) {
      return("8")
    } else {
      return(paste0(paste0(rep("9", tamanho - 1), collapse = ""), "8"))
    }
  }

  if (toupper(as.character(tipo)) == "N") {
    return("-3")
  }

  NA_character_
}

variaveis_com_categoria <- unique(dic_categorias$variavel)

metadados_variaveis_validacao <- dic_variaveis %>%
  mutate(
    tamanho_num = suppressWarnings(as.integer(tamanho)),
    tamanho_num = ifelse(is.na(tamanho_num) | tamanho_num < 1, 1L, tamanho_num),
    eh_categorica = variavel %in% variaveis_com_categoria,
    codigo_nao_resposta = mapply(
      calcular_codigo_nao_resposta,
      eh_categorica,
      tipo,
      tamanho_num,
      USE.NAMES = FALSE
    ),
    codigo_invalido = mapply(
      calcular_codigo_invalido,
      eh_categorica,
      tipo,
      tamanho_num,
      USE.NAMES = FALSE
    ),
    codigo_nao_se_aplica = NA_character_,
    classe_nao_resposta = "NAO_RESPOSTA",
    classe_invalido = "INVALIDO",
    classe_nao_se_aplica = "NAO_SE_APLICA"
  ) %>%
  select(
    modulo, variavel, question, descricao, tamanho, tipo,
    tamanho_num, eh_categorica,
    codigo_nao_resposta, codigo_invalido, codigo_nao_se_aplica,
    classe_nao_resposta, classe_invalido, classe_nao_se_aplica
  ) %>%
  arrange(modulo, variavel)

categorias_validas_expandido <- dic_categorias %>%
  mutate(
    classe_valor = "VALIDO",
    categoria_especial = FALSE,
    origem_categoria = "SAR"
  )

categorias_nao_resposta <- metadados_variaveis_validacao %>%
  filter(!is.na(codigo_nao_resposta), trimws(codigo_nao_resposta) != "") %>%
  transmute(
    modulo,
    variavel,
    question,
    valor = codigo_nao_resposta,
    designacao = "Não resposta",
    classe_valor = "NAO_RESPOSTA",
    categoria_especial = TRUE,
    origem_categoria = "VALIDACAO"
  )

categorias_invalidas <- metadados_variaveis_validacao %>%
  filter(!is.na(codigo_invalido), trimws(codigo_invalido) != "") %>%
  transmute(
    modulo,
    variavel,
    question,
    valor = codigo_invalido,
    designacao = "Valor inválido",
    classe_valor = "INVALIDO",
    categoria_especial = TRUE,
    origem_categoria = "VALIDACAO"
  )

categorias_nao_se_aplica <- metadados_variaveis_validacao %>%
  transmute(
    modulo,
    variavel,
    question,
    valor = NA_character_,
    designacao = "Não se aplica",
    classe_valor = "NAO_SE_APLICA",
    categoria_especial = TRUE,
    origem_categoria = "VALIDACAO"
  )

dicionario_validacao_expandido <- bind_rows(
  categorias_validas_expandido,
  categorias_nao_resposta,
  categorias_invalidas,
  categorias_nao_se_aplica
) %>%
  distinct(modulo, variavel, valor, classe_valor, .keep_all = TRUE) %>%
  arrange(modulo, variavel, classe_valor, valor)

labels_categorias_expandido <- dicionario_validacao_expandido %>%
  mutate(
    valor = as.character(valor),
    designacao = as.character(designacao)
  ) %>%
  distinct(variavel, valor, designacao, classe_valor)

lista_labels_categorias_expandido <- split(
  labels_categorias_expandido,
  labels_categorias_expandido$variavel
)

for (v in names(lista_labels_categorias_expandido)) {
  temp <- lista_labels_categorias_expandido[[v]]
  vetor_labels <- temp$designacao
  names(vetor_labels) <- temp$valor
  lista_labels_categorias_expandido[[v]] <- vetor_labels
}

obter_classe_valor_validacao <- function(nome_variavel, valor) {
  nome_variavel <- str_to_upper(as.character(nome_variavel))
  valor <- as.character(valor)

  temp <- dicionario_validacao_expandido %>%
    filter(variavel == nome_variavel)

  if (nrow(temp) == 0) {
    return(NA_character_)
  }

  if (is.na(valor) || trimws(valor) == "") {
    temp_na <- temp %>% filter(classe_valor == "NAO_SE_APLICA")
    if (nrow(temp_na) > 0) return("NAO_SE_APLICA")
  }

  temp_valor <- temp %>% filter(as.character(.data$valor) == valor)

  if (nrow(temp_valor) > 0) {
    return(temp_valor$classe_valor[1])
  }

  return("INVALIDO")
}



# ------------------------------------------------------------
# 15. Relatório básico do dicionário
# ------------------------------------------------------------

relatorio_dicionario <- data.frame(
  item = c(
    "arquivo_dicionario",
    "abas_lidas",
    "colunas_esperadas",
    "colunas_extras_ignoradas",
    "total_linhas_brutas",
    "total_variaveis_distintas",
    "total_categorias",
    "total_modulos",
    "total_labels_variaveis",
    "total_variaveis_com_labels_categorias"
  ),
  valor = c(
    arquivo_dicionario,
    paste(abas_dicionario, collapse = "; "),
    paste(colunas_esperadas, collapse = "; "),
    colunas_extras_txt,
    nrow(dic_bruto),
    nrow(dic_variaveis),
    nrow(dic_categorias),
    nrow(dic_modulos),
    length(lista_labels_variaveis),
    length(lista_labels_categorias)
  ),
  stringsAsFactors = FALSE
)

relatorio_dicionario <- bind_rows(
  relatorio_dicionario,
  data.frame(
    item = c(
      "total_categorias_dicionario_expandido",
      "total_metadados_variaveis_validacao",
      "pasta_dicionarios_validacao"
    ),
    valor = c(
      nrow(dicionario_validacao_expandido),
      nrow(metadados_variaveis_validacao),
      pasta_dicionarios_validacao
    ),
    stringsAsFactors = FALSE
  )
)


# ------------------------------------------------------------
# 16. Verificações de qualidade do dicionário
# ------------------------------------------------------------

variaveis_sem_nome <- dic_bruto %>%
  filter(is.na(variavel))

variaveis_sem_modulo <- dic_bruto %>%
  filter(is.na(modulo))

variaveis_desc_duplicada <- dic_variaveis %>%
  group_by(modulo, variavel) %>%
  summarise(qtd_descricoes = n_distinct(descricao, na.rm = TRUE), .groups = "drop") %>%
  filter(qtd_descricoes > 1)

categorias_duplicadas <- dic_categorias %>%
  group_by(variavel, valor) %>%
  summarise(qtd_designacoes = n_distinct(designacao, na.rm = TRUE), .groups = "drop") %>%
  filter(qtd_designacoes > 1)

variaveis_sem_descricao <- dic_variaveis %>%
  filter(is.na(descricao))

categorias_sem_designacao <- dic_categorias %>%
  filter(is.na(designacao))

alertas_dicionario <- data.frame(
  controle = c(
    "linhas_sem_variavel",
    "linhas_sem_modulo",
    "variaveis_com_descricoes_diferentes",
    "categorias_com_designacoes_diferentes",
    "variaveis_sem_descricao",
    "categorias_sem_designacao"
  ),
  ocorrencias = c(
    nrow(variaveis_sem_nome),
    nrow(variaveis_sem_modulo),
    nrow(variaveis_desc_duplicada),
    nrow(categorias_duplicadas),
    nrow(variaveis_sem_descricao),
    nrow(categorias_sem_designacao)
  ),
  stringsAsFactors = FALSE
)


# ------------------------------------------------------------
# 17. Salvar saídas de auditoria do dicionário
# ------------------------------------------------------------
# Todas recebem id_execucao no nome para evitar sobrescrita.

arquivo_dic_variaveis <- file.path(
  pasta_resumos,
  paste0("dic_variaveis.csv")
)

arquivo_dic_categorias <- file.path(
  pasta_resumos,
  paste0("dic_categorias.csv")
)

arquivo_dic_modulos <- file.path(
  pasta_resumos,
  paste0("dic_modulos.csv")
)

arquivo_labels_variaveis <- file.path(
  pasta_resumos,
  paste0("labels_variaveis.csv")
)

arquivo_labels_categorias <- file.path(
  pasta_resumos,
  paste0("labels_categorias.csv")
)

arquivo_alertas_dic <- file.path(
  pasta_resumos,
  paste0("alertas_dicionario.csv")
)

arquivo_relatorio_dic <- file.path(
  pasta_resumos,
  paste0("relatorio_dicionario.csv")
)

arquivo_dicionario_validacao_expandido_csv <- file.path(
  pasta_dicionarios_validacao,
  paste0("dicionario_validacao_expandido.csv")
)

arquivo_dicionario_validacao_expandido_rds <- file.path(
  pasta_dicionarios_validacao,
  paste0("dicionario_validacao_expandido.rds")
)

arquivo_dicionario_validacao_expandido_atual_rds <- file.path(
  pasta_dicionarios_validacao,
  "dicionario_validacao_expandido_atual.rds"
)

arquivo_metadados_variaveis_validacao_csv <- file.path(
  pasta_dicionarios_validacao,
  paste0("metadados_variaveis_validacao.csv")
)

arquivo_metadados_variaveis_validacao_rds <- file.path(
  pasta_dicionarios_validacao,
  paste0("metadados_variaveis_validacao.rds")
)

arquivo_metadados_variaveis_validacao_atual_rds <- file.path(
  pasta_dicionarios_validacao,
  "metadados_variaveis_validacao_atual.rds"
)

write_csv2(dic_variaveis, arquivo_dic_variaveis)
write_csv2(dic_categorias, arquivo_dic_categorias)
write_csv2(dic_modulos, arquivo_dic_modulos)
write_csv2(labels_variaveis, arquivo_labels_variaveis)
write_csv2(labels_categorias, arquivo_labels_categorias)
write_csv2(alertas_dicionario, arquivo_alertas_dic)
write_csv2(relatorio_dicionario, arquivo_relatorio_dic)
write_csv2(dicionario_validacao_expandido, arquivo_dicionario_validacao_expandido_csv)
write_csv2(metadados_variaveis_validacao, arquivo_metadados_variaveis_validacao_csv)

saveRDS(dicionario_validacao_expandido, arquivo_dicionario_validacao_expandido_rds)
saveRDS(dicionario_validacao_expandido, arquivo_dicionario_validacao_expandido_atual_rds)
saveRDS(metadados_variaveis_validacao, arquivo_metadados_variaveis_validacao_rds)
saveRDS(metadados_variaveis_validacao, arquivo_metadados_variaveis_validacao_atual_rds)

# ------------------------------------------------------------
# 17.1 Inicializar dicionário de regras de validação
# ------------------------------------------------------------
# O cadastro será alimentado pelos scripts de validação conforme as regras
# forem registradas. Se já existir um cadastro atual, ele é preservado para
# manter os mesmos identificadores entre execuções.

arquivo_dicionario_regras_validacao_atual_rds <- file.path(
  pasta_dicionarios_validacao,
  "dicionario_regras_validacao_atual.rds"
)

arquivo_dicionario_regras_validacao_atual_csv <- file.path(
  pasta_dicionarios_validacao,
  "dicionario_regras_validacao_atual.csv"
)

if (!file.exists(arquivo_dicionario_regras_validacao_atual_rds)) {
  dicionario_regras_validacao <- data.frame(
    id_regra = character(),
    prefixo = character(),
    modulo = character(),
    script = character(),
    variavel_codigo = character(),
    variavel_descricao = character(),
    regra_descricao = character(),
    detalhe_modelo = character(),
    gravidade = character(),
    chave_regra = character(),
    ativa = logical(),
    primeira_execucao = character(),
    ultima_execucao = character(),
    stringsAsFactors = FALSE
  )

  saveRDS(dicionario_regras_validacao, arquivo_dicionario_regras_validacao_atual_rds)
  write_csv2(dicionario_regras_validacao, arquivo_dicionario_regras_validacao_atual_csv)
} else {
  dicionario_regras_validacao <- readRDS(arquivo_dicionario_regras_validacao_atual_rds)
}


# ------------------------------------------------------------
# 18. Mensagem final
# ------------------------------------------------------------

if (exists("opcoes_execucao")) {
  mostrar_msg <- isTRUE(opcoes_execucao$mostrar_mensagens_console)
} else {
  mostrar_msg <- TRUE
}

if (mostrar_msg) {
  cat("============================================================\n")
  cat("Dicionário SAR carregado com sucesso\n")
  cat("Arquivo:", arquivo_dicionario, "\n")
  cat("Abas lidas:", paste(abas_dicionario, collapse = "; "), "\n")
  cat("Total de variáveis:", nrow(dic_variaveis), "\n")
  cat("Total de categorias:", nrow(dic_categorias), "\n")
  cat("Total de módulos:", nrow(dic_modulos), "\n")
  cat("Total de labels de variáveis:", length(lista_labels_variaveis), "\n")
  cat("Total de variáveis com labels de categorias:", length(lista_labels_categorias), "\n")
  cat("Arquivos de auditoria gravados em:", pasta_resumos, "\n")
  cat("Dicionário expandido gravado em:", pasta_dicionarios_validacao, "\n")
  cat("Total de categorias no dicionário expandido:", nrow(dicionario_validacao_expandido), "\n")
  cat("ID da execução nos arquivos:", id_execucao, "\n")
  cat("============================================================\n")
}