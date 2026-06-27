# ============================================================
# 13_validar_listagem_no_individuo.R
# RGPH4 - Validação diária da listagem de indivíduos dentro de individuo.csv
# ============================================================
# Este script valida a parte de LISTAGEM DE INDIVÍDUOS que está
# gravada na tabela individuo.csv.
#
# No servidor, a tabela de listagem e o questionário individual completo
# foram mergeados em uma única tabela: individuo.csv.
#
# Deve ser executado depois de:
#   01_configuracao.R
#   02_ler_dicionario.R
#   03_ler_dados_brutos.R
#   04_auditar_estrutura_tabelas.R
#   05_preparar_bases_derivadas.R
#   10_validar_edificio.R
#   11_validar_alojamento.R
#   12_validar_agregado.R
#
# Princípios:
# - Não alterar os dados originais.
# - Não transformar vazios em NA.
# - Usar campo_vazio() apenas no momento da regra.
# - Registrar somente falhas que não deveriam passar pelo XML/CAPI.
#
# Regras centrais deste script:
# - validar identificadores e domínios da listagem;
# - validar sexo, residência/presença e parentesco;
# - verificar se há exatamente um chefe residente habitual por agregado;
# - verificar se a primeira pessoa residente habitual listada é o chefe;
# - validar VISITA vazia/inconsistente conforme IND0040 e IND0050;
# - verificar a falha conhecida: IND0040=2 e IND0050=2 com
#   questionário individual completo preenchido indevidamente;
# - gerar CSV e HTML de acompanhamento.
# ============================================================


# ------------------------------------------------------------
# 1. Pacotes necessários
# ------------------------------------------------------------

library(dplyr)
library(readr)
library(stringr)


# ------------------------------------------------------------
# 2. Verificações iniciais
# ------------------------------------------------------------

if (!exists("individuo")) {
  stop("Objeto 'individuo' não existe. Execute antes o script 03_ler_dados_brutos.R.")
}

if (!exists("agregado")) {
  agregado <- data.frame()
}

if (!exists("pasta_falhas")) {
  stop("Objeto 'pasta_falhas' não existe. Execute antes o script 01_configuracao.R.")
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

if (!exists("campo_vazio")) {
  campo_vazio <- function(x) {
    is.na(x) | trimws(as.character(x)) == ""
  }
}

if (!exists("igual_codigo")) {
  igual_codigo <- function(x, codigo) {
    trimws(as.character(x)) == as.character(codigo)
  }
}

if (!exists("em_codigos")) {
  em_codigos <- function(x, codigos) {
    trimws(as.character(x)) %in% as.character(codigos)
  }
}

if (!exists("vars_questionario_individual_completo")) {
  vars_questionario_individual_completo <- c(
    "IND0070", "IND0071", "IND0072", "IND0073",
    "IND0080", "IND0081", "IND0082",
    "IDADE_INDIVIDUO_EM_ANOS",
    "IND0090", "IND0100", "IND0110", "IND0111", "IND0112",
    "IND0113", "IND0114", "IND0115", "IND0116", "IND0117", "IND0117X",
    "IND0120", "IND0130", "IND0140", "IND0150",
    "IND0160", "IND0163", "IND0166", "IND0170", "IND0180", "IND0190",
    "IND0200", "IND0201", "IND0210", "IND0211",
    "IND0220", "IND0230", "IND0240", "IND0250", "IND0260", "IND0270",
    "IND0280", "IND0290", "IND0300", "IND0310", "IND0320", "IND0330", "IND0340",
    "IND0350", "IND0361", "IND0362", "IND0363", "IND0364", "IND0365",
    "IND0366", "IND0367", "IND0368", "IND0369", "IND0370",
    "IND0380", "IND0381", "IND0390",
    "IND0400", "IND0410", "IND0420", "IND0430", "IND0440", "IND0450",
    "IND0460", "IND0470",
    "IND0480", "IND0490", "IND0501", "IND0502", "IND0511", "IND0512",
    "IND0513", "IND0514", "IND0515", "IND0520", "IND052A", "IND052B", "IND052C",
    "IND0530", "IND0540",
    "RE01", "RE02"
  )
}

for (p in c(pasta_falhas, pasta_resumos, pasta_relatorios)) {
  if (!dir.exists(p)) {
    dir.create(p, recursive = TRUE, showWarnings = FALSE)
  }
}


# ------------------------------------------------------------
# 3. Criar base de falhas da listagem
# ------------------------------------------------------------

falhas_listagem <- data.frame(
  modulo = character(),
  id_registro = character(),
  COD_REGIAO = character(),
  COD_SETOR = character(),
  COD_DR = character(),
  COD_LOC = character(),
  EDA000 = character(),
  ALA000 = character(),
  AFA000 = character(),
  INA000 = character(),
  IND0010 = character(),
  variavel = character(),
  regra = character(),
  detalhe = character(),
  gravidade = character(),
  stringsAsFactors = FALSE
)

pegar_valor <- function(df, coluna, ids) {
  if (coluna %in% names(df)) {
    return(as.character(df[[coluna]][ids]))
  } else {
    return(rep("", length(ids)))
  }
}

adicionar_falha_listagem <- function(ids, variavel, regra, detalhe, gravidade = "Alta") {
  
  ids <- ids[!is.na(ids)]
  
  if (length(ids) == 0) {
    return(NULL)
  }
  
  novas <- data.frame(
    modulo = "individuo_listagem",
    id_registro = as.character(ids),
    COD_REGIAO = pegar_valor(individuo, "COD_REGIAO", ids),
    COD_SETOR = pegar_valor(individuo, "COD_SETOR", ids),
    COD_DR = pegar_valor(individuo, "COD_DR", ids),
    COD_LOC = pegar_valor(individuo, "COD_LOC", ids),
    EDA000 = pegar_valor(individuo, "EDA000", ids),
    ALA000 = pegar_valor(individuo, "ALA000", ids),
    AFA000 = pegar_valor(individuo, "AFA000", ids),
    INA000 = pegar_valor(individuo, "INA000", ids),
    IND0010 = pegar_valor(individuo, "IND0010", ids),
    variavel = variavel,
    regra = regra,
    detalhe = detalhe,
    gravidade = gravidade,
    stringsAsFactors = FALSE
  )
  
  falhas_listagem <<- bind_rows(falhas_listagem, novas)
}

converter_numero_local <- function(x) {
  x <- trimws(as.character(x))
  x[campo_vazio(x)] <- NA
  x <- gsub(",", ".", x, fixed = TRUE)
  suppressWarnings(as.numeric(x))
}

linha_tem_algum_preenchimento <- function(df, vars) {
  
  vars_existentes <- vars[vars %in% names(df)]
  
  if (length(vars_existentes) == 0) {
    return(rep(FALSE, nrow(df)))
  }
  
  matriz <- do.call(
    cbind,
    lapply(vars_existentes, function(v) {
      !campo_vazio(df[[v]])
    })
  )
  
  if (is.null(dim(matriz))) {
    matriz <- matrix(matriz, ncol = 1)
  }
  
  resultado <- rowSums(matriz, na.rm = TRUE) > 0
  
  if (length(resultado) != nrow(df)) {
    stop("Erro interno em linha_tem_algum_preenchimento(): resultado com tamanho diferente do número de linhas da base.")
  }
  
  return(resultado)
}



# ------------------------------------------------------------
# Filtro metodológico: somente alojamentos comuns
# ------------------------------------------------------------
# Registros com INACOL = 1 correspondem a alojamentos coletivos e
# não devem entrar nas validações dos scripts 13 e 14.
# Variáveis iniciadas por INU pertencem às pessoas residentes em
# alojamentos coletivos e também são removidas da análise.

filtrar_individuos_alojamentos_comuns_local <- function(df) {
  if (is.null(df) || !is.data.frame(df)) {
    return(df)
  }

  df <- as.data.frame(df, stringsAsFactors = FALSE)
  df$LINHA_ORIGINAL_VALIDACAO <- seq_len(nrow(df))

  nomes_upper <- toupper(names(df))
  names(df) <- nomes_upper

  n_inicial <- nrow(df)

  if ("INACOL" %in% names(df)) {
    inac <- trimws(as.character(df$INACOL))

    # Mantém somente alojamentos comuns.
    # Exclui INACOL = 1 ou 01. Se a variável estiver rotulada como texto
    # começando por "1", também exclui.
    df <- df[
      !(inac %in% c("1", "01") | grepl("^0?1(\\D|$)", inac)),
      ,
      drop = FALSE
    ]
  } else {
    warning("Variável INACOL não encontrada. O filtro de alojamentos coletivos não foi aplicado.")
  }

  vars_inu <- grep("^INU", names(df), value = TRUE)

  if (length(vars_inu) > 0) {
    df <- df[, setdiff(names(df), vars_inu), drop = FALSE]
  }

  attr(df, "registros_antes_filtro_inacol") <- n_inicial
  attr(df, "registros_depois_filtro_inacol") <- nrow(df)
  attr(df, "registros_excluidos_inacol_1") <- n_inicial - nrow(df)
  attr(df, "variaveis_inu_removidas") <- vars_inu

  df
}

remapear_id_registro_para_base_original_local <- function(falhas, base_filtrada) {
  if (is.null(falhas) || !is.data.frame(falhas) || nrow(falhas) == 0) {
    return(falhas)
  }

  if (!("id_registro" %in% names(falhas))) {
    return(falhas)
  }

  if (!("LINHA_ORIGINAL_VALIDACAO" %in% names(base_filtrada))) {
    return(falhas)
  }

  ids_filtrados <- suppressWarnings(as.integer(falhas$id_registro))
  ok <- !is.na(ids_filtrados) &
    ids_filtrados >= 1 &
    ids_filtrados <= nrow(base_filtrada)

  falhas$id_registro[ok] <- base_filtrada$LINHA_ORIGINAL_VALIDACAO[ids_filtrados[ok]]

  falhas
}


# ------------------------------------------------------------
# 4. Se a tabela estiver vazia, registrar alerta e encerrar
# ------------------------------------------------------------

individuo_base_completa_antes_filtro_13 <- individuo

individuo <- filtrar_individuos_alojamentos_comuns_local(individuo)

registros_antes_filtro_inacol_13 <- attr(individuo, "registros_antes_filtro_inacol")
registros_depois_filtro_inacol_13 <- attr(individuo, "registros_depois_filtro_inacol")
registros_excluidos_inacol_1_13 <- attr(individuo, "registros_excluidos_inacol_1")
variaveis_inu_removidas_13 <- attr(individuo, "variaveis_inu_removidas")

if (exists("vars_questionario_individual_completo")) {
  vars_questionario_individual_completo <- vars_questionario_individual_completo[
    !grepl("^INU", toupper(vars_questionario_individual_completo))
  ]
}


if (nrow(individuo) == 0) {
  
  falhas_listagem <- bind_rows(
    falhas_listagem,
    data.frame(
      modulo = "individuo_listagem",
      id_registro = "",
      COD_REGIAO = "",
      COD_SETOR = "",
      COD_DR = "",
      COD_LOC = "",
      EDA000 = "",
      ALA000 = "",
      AFA000 = "",
      INA000 = "",
      IND0010 = "",
      variavel = "individuo",
      regra = "Tabela vazia",
      detalhe = "A tabela individuo não possui registros na execução atual.",
      gravidade = "Alerta",
      stringsAsFactors = FALSE
    )
  )
  
} else {
  
  # ----------------------------------------------------------
  # 5. Criar derivadas auxiliares da listagem
  # ----------------------------------------------------------
  # Estas variáveis não substituem as originais. Servem apenas para validação.
  
  if (all(c("IND0040", "IND0050") %in% names(individuo))) {
    individuo$LISTAGEM_VISITANTE_SERVIDOR <- ifelse(
      igual_codigo(individuo$IND0040, 2) & igual_codigo(individuo$IND0050, 1),
      1,
      0
    )
    
    individuo$LISTAGEM_FORA_UNIVERSO_INDIVIDUO_SERVIDOR <- ifelse(
      igual_codigo(individuo$IND0040, 2) & igual_codigo(individuo$IND0050, 2),
      1,
      0
    )
    
    individuo$LISTAGEM_RESIDENTE_SERVIDOR <- ifelse(
      igual_codigo(individuo$IND0040, 1),
      1,
      0
    )
  } else {
    individuo$LISTAGEM_VISITANTE_SERVIDOR <- 0
    individuo$LISTAGEM_FORA_UNIVERSO_INDIVIDUO_SERVIDOR <- 0
    individuo$LISTAGEM_RESIDENTE_SERVIDOR <- 0
  }
  
  individuo$LISTAGEM_NO_UNIVERSO_QUESTIONARIO_COMPLETO_SERVIDOR <- ifelse(
    individuo$LISTAGEM_FORA_UNIVERSO_INDIVIDUO_SERVIDOR == 1,
    0,
    1
  )
  
  # ----------------------------------------------------------
  # 6. Verificação de domínios válidos pelo dicionário
  # ----------------------------------------------------------
  
  vars_dominios_listagem <- c(
    "IND0030", "IND0040", "IND0050", "IND0060", "VISITA"
  )
  
  if (exists("lista_dominios")) {
    
    for (v in vars_dominios_listagem) {
      
      if (v %in% names(individuo) && v %in% names(lista_dominios)) {
        
        valores_validos <- as.character(lista_dominios[[v]])
        
        ids <- which(
          !campo_vazio(individuo[[v]]) &
            !(trimws(as.character(individuo[[v]])) %in% valores_validos)
        )
        
        adicionar_falha_listagem(
          ids,
          v,
          "Valor fora do domínio",
          paste0("Valor observado em ", v, " não pertence ao domínio definido no dicionário SAR."),
          "Crítica"
        )
      }
    }
  }
  
  # ----------------------------------------------------------
  # 7. Identificadores obrigatórios e integridade com agregado
  # ----------------------------------------------------------
  
  vars_id_obrigatorias <- c("AFA000", "INA000", "IND0010", "COD_DR")
  
  for (v in vars_id_obrigatorias) {
    if (v %in% names(individuo)) {
      ids <- which(campo_vazio(individuo[[v]]))
      adicionar_falha_listagem(
        ids,
        v,
        "Identificador obrigatório vazio",
        paste0(v, " está vazio no registro da listagem de indivíduos."),
        "Crítica"
      )
    }
  }
  
  if ("AFA000" %in% names(individuo) && "AFA000" %in% names(agregado)) {
    ids <- which(
      !campo_vazio(individuo$AFA000) &
        !(as.character(individuo$AFA000) %in% as.character(agregado$AFA000))
    )
    
    adicionar_falha_listagem(
      ids,
      "AFA000",
      "Indivíduo sem agregado pai",
      "AFA000 do indivíduo não foi encontrado na tabela de agregado.",
      "Crítica"
    )
  }
  
  if ("INA000" %in% names(individuo)) {
    ids <- which(!campo_vazio(individuo$INA000) & duplicated(individuo$INA000))
    adicionar_falha_listagem(
      ids,
      "INA000",
      "Duplicidade de identificador de indivíduo",
      "INA000 aparece mais de uma vez na tabela individuo.",
      "Crítica"
    )
  }
  
  if (all(c("AFA000", "IND0010") %in% names(individuo))) {
    chave_ordem <- paste0(as.character(individuo$AFA000), "|", as.character(individuo$IND0010))
    
    ids <- which(
      !campo_vazio(individuo$AFA000) &
        !campo_vazio(individuo$IND0010) &
        duplicated(chave_ordem)
    )
    
    adicionar_falha_listagem(
      ids,
      "AFA000/IND0010",
      "Duplicidade de ordem da pessoa dentro do agregado",
      "A combinação AFA000 + IND0010 aparece mais de uma vez na tabela individuo.",
      "Crítica"
    )
  }
  
  # ----------------------------------------------------------
  # 8. Nome/apelido e sexo
  # ----------------------------------------------------------
  # Usa os campos de nome que existirem na base. A exigência é que pelo menos
  # um campo nominal da listagem esteja preenchido.
  
  vars_nome_possiveis <- c("IND0020", "IND0021", "IND0022", "NOME_INDIVIDUO")
  vars_nome_existentes <- vars_nome_possiveis[vars_nome_possiveis %in% names(individuo)]
  
  if (length(vars_nome_existentes) > 0) {
    tem_nome <- linha_tem_algum_preenchimento(individuo, vars_nome_existentes)
    
    ids <- which(!tem_nome)
    adicionar_falha_listagem(
      ids,
      paste(vars_nome_existentes, collapse = "/"),
      "Nome/apelido não preenchido",
      "Nenhum campo nominal da listagem está preenchido para o indivíduo.",
      "Crítica"
    )
  }
  
  # Regra opcional de consistência dos nomes consolidados, quando as
  # variáveis auxiliares existem na base. O XML concatena IND0020 e IND0021
  # para formar IND0022 e NOME_INDIVIDUO. A verificação usa comparação
  # normalizada para evitar diferença apenas por espaços duplos.
  if (all(c("IND0020", "IND0021", "IND0022") %in% names(individuo))) {
    nome_esperado <- stringr::str_squish(paste(individuo$IND0020, individuo$IND0021))
    nome_observado <- stringr::str_squish(as.character(individuo$IND0022))
    
    ids <- which(
      !campo_vazio(nome_esperado) &
        !campo_vazio(nome_observado) &
        nome_esperado != nome_observado
    )
    
    adicionar_falha_listagem(
      ids,
      "IND0022",
      "Nome consolidado diferente da concatenação dos nomes",
      "IND0022 deveria corresponder à concatenação normalizada de IND0020 e IND0021, quando esses campos existem.",
      "Média"
    )
  }
  
  if (all(c("IND0022", "NOME_INDIVIDUO") %in% names(individuo))) {
    nome_22 <- stringr::str_squish(as.character(individuo$IND0022))
    nome_consolidado <- stringr::str_squish(as.character(individuo$NOME_INDIVIDUO))
    
    ids <- which(
      !campo_vazio(nome_22) &
        !campo_vazio(nome_consolidado) &
        nome_22 != nome_consolidado
    )
    
    adicionar_falha_listagem(
      ids,
      "NOME_INDIVIDUO",
      "Nome do indivíduo diferente de IND0022",
      "NOME_INDIVIDUO deveria corresponder ao nome consolidado IND0022, quando ambos existem.",
      "Média"
    )
  }
  
  if ("IND0030" %in% names(individuo)) {
    ids <- which(campo_vazio(individuo$IND0030))
    adicionar_falha_listagem(
      ids,
      "IND0030",
      "Sexo não preenchido",
      "IND0030 está vazio. O sexo deveria estar preenchido na listagem.",
      "Crítica"
    )
    
    ids <- which(!campo_vazio(individuo$IND0030) & !em_codigos(individuo$IND0030, c(1, 2)))
    adicionar_falha_listagem(
      ids,
      "IND0030",
      "Categoria inválida",
      "IND0030 deve assumir apenas 1=Masculino ou 2=Feminino.",
      "Crítica"
    )
  }
  
 
  
  # ----------------------------------------------------------
  # 9. Residência habitual / presença e universo do indivíduo completo
  # ----------------------------------------------------------
  # Lógica operacional :
  # IND0040 = 1 e IND0050 = 1 -> residente presente;
  # IND0040 = 1 e IND0050 = 2 -> residente ausente;
  # IND0040 = 2 e IND0050 = 1 -> visitante;
  # IND0040 = 2 e IND0050 = 2 -> fora do universo do questionário completo.
  
  if ("IND0040" %in% names(individuo)) {
    ids <- which(campo_vazio(individuo$IND0040))
    adicionar_falha_listagem(
      ids,
      "IND0040",
      "Residência habitual não preenchida",
      "IND0040 está vazio. A situação de residência deveria estar preenchida.",
      "Crítica"
    )
    
    ids <- which(!campo_vazio(individuo$IND0040) & !em_codigos(individuo$IND0040, c(1, 2)))
    adicionar_falha_listagem(
      ids,
      "IND0040",
      "Categoria inválida",
      "IND0040 deve assumir apenas as categorias 1 ou 2.",
      "Crítica"
    )
  }
  
  if (all(c("IND0040", "IND0050") %in% names(individuo))) {
    
    # IND0050 deve ser preenchida tanto para residentes quanto para não residentes,
    # pois define se a pessoa passou a noite precedente no agregado.
    ids <- which(em_codigos(individuo$IND0040, c(1, 2)) & campo_vazio(individuo$IND0050))
    adicionar_falha_listagem(
      ids,
      "IND0050",
      "Presença na noite precedente não preenchida",
      "IND0040=1 ou 2 exige preenchimento de IND0050 para classificar residente presente, residente ausente, visitante ou pessoa fora do universo.",
      "Crítica"
    )
    
    ids <- which(!campo_vazio(individuo$IND0050) & !em_codigos(individuo$IND0050, c(1, 2)))
    adicionar_falha_listagem(
      ids,
      "IND0050",
      "Categoria inválida",
      "IND0050 deve assumir apenas as categorias 1 ou 2.",
      "Crítica"
    )
  }
  
  # Verificação da variável VISITA, se existir na base.
  # VISITA deve ser sempre calculada quando IND0040 e IND0050 estão preenchidas.
  # VISITA deve ser 1 apenas quando IND0040=2 e IND0050=1.
  # Residentes habituais, presentes ou ausentes, e pessoas fora do universo devem ter VISITA=0.
  if (all(c("IND0040", "IND0050", "VISITA") %in% names(individuo))) {
    
    visita_esperada <- ifelse(
      igual_codigo(individuo$IND0040, 2) & igual_codigo(individuo$IND0050, 1),
      "1",
      "0"
    )
    
    ids <- which(
      !campo_vazio(individuo$IND0040) &
        !campo_vazio(individuo$IND0050) &
        campo_vazio(individuo$VISITA)
    )
    
    adicionar_falha_listagem(
      ids,
      "VISITA",
      "VISITA não preenchida",
      "Quando IND0040 e IND0050 estão preenchidas, VISITA deve ser calculada pelo XML: 1 apenas quando IND0040=2 e IND0050=1; 0 nos demais casos.",
      "Crítica"
    )
    
    ids <- which(
      !campo_vazio(individuo$VISITA) &
        as.character(individuo$VISITA) != visita_esperada
    )
    
    adicionar_falha_listagem(
      ids,
      "VISITA",
      "VISITA diferente da regra calculada no servidor",
      "VISITA deveria ser 1 apenas quando IND0040=2 e IND0050=1; residentes habituais, presentes ou ausentes, e pessoas fora do universo deveriam ter VISITA=0.",
      "Crítica"
    )
  }
  
  
  # ----------------------------------------------------------
  # 10. Falha conhecida: fora do universo com questionário completo aberto
  # ----------------------------------------------------------
  # Condição:
  # IND0040 = 2 e IND0050 = 2 -> questionário individual completo deve ficar vazio.
  
  vars_questionario_existentes <- vars_questionario_individual_completo[
    vars_questionario_individual_completo %in% names(individuo)
  ]
  
  if (all(c("IND0040", "IND0050") %in% names(individuo)) && length(vars_questionario_existentes) > 0) {
    
    completo_preenchido <- linha_tem_algum_preenchimento(individuo, vars_questionario_existentes)
    
    ids <- which(
      igual_codigo(individuo$IND0040, 2) &
        igual_codigo(individuo$IND0050, 2) &
        completo_preenchido
    )
    
    adicionar_falha_listagem(
      ids,
      "IND0040/IND0050/questionario_individual",
      "Questionário individual completo aberto fora do universo",
      "IND0040=2 e IND0050=2 deveriam encerrar o fluxo. Há variáveis do questionário individual completo preenchidas. Falha conhecida do XML/APK em monitoramento.",
      "Falha conhecida XML/APK"
    )
  }
  
  # ----------------------------------------------------------
  # 11. Parentesco com chefe do agregado
  # ----------------------------------------------------------
  # Para residentes e visitantes, IND0060 deve existir.
  # A categoria 1 é tratada como chefe do agregado.
  # A categoria 2 é tratada como cônjuge/companheiro(a), quando existir no dicionário.
  
  universo_parentesco <- rep(FALSE, nrow(individuo))
  
  if (all(c("IND0040", "IND0050") %in% names(individuo))) {
    universo_parentesco <- igual_codigo(individuo$IND0040, 1) |
      (igual_codigo(individuo$IND0040, 2) & igual_codigo(individuo$IND0050, 1))
  } else if ("IND0040" %in% names(individuo)) {
    universo_parentesco <- igual_codigo(individuo$IND0040, 1)
  }
  
  if ("IND0060" %in% names(individuo)) {
    ids <- which(universo_parentesco & campo_vazio(individuo$IND0060))
    adicionar_falha_listagem(
      ids,
      "IND0060",
      "Relação de parentesco não preenchida",
      "Pessoa no universo da listagem residencial/visitante deveria ter IND0060 preenchida.",
      "Crítica"
    )
    
    ids <- which(individuo$LISTAGEM_VISITANTE_SERVIDOR == 1 & em_codigos(individuo$IND0060, c(1, 2)))
    adicionar_falha_listagem(
      ids,
      "IND0060",
      "Visitante com parentesco de chefe ou cônjuge",
      "Visitante não deve ser registrado como chefe ou cônjuge/companheiro(a) do agregado.",
      "Crítica"
    )
  }
  
  if (all(c("IND0060", "IND0060A") %in% names(individuo))) {
    ids <- which(igual_codigo(individuo$IND0060, 96) & campo_vazio(individuo$IND0060A))
    adicionar_falha_listagem(
      ids,
      "IND0060A",
      "Outro parentesco sem especificação",
      "IND0060=96 exige preenchimento de IND0060A.",
      "Crítica"
    )
    
    ids <- which(!igual_codigo(individuo$IND0060, 96) & !campo_vazio(individuo$IND0060A))
    adicionar_falha_listagem(
      ids,
      "IND0060A",
      "Especificação de outro parentesco preenchida indevidamente",
      "IND0060A está preenchida, mas IND0060 não é 96=Outro.",
      "Média"
    )
  }
  
  # ----------------------------------------------------------
  # 12. Chefe do agregado
  # ----------------------------------------------------------
  # Pelo XML da listagem:
  # - pessoas fora do universo (IND0040=2 e IND0050=2) não entram na regra;
  # - visitantes não podem ser chefe nem cônjuge, regra já aplicada acima;
  # - deve haver um e apenas um chefe entre os residentes habituais do agregado;
  # - a primeira pessoa residente habitual listada no agregado deve ser o chefe.
  
  if (all(c("AFA000", "IND0060", "IND0040") %in% names(individuo))) {
    
    individuo$LISTAGEM_UNIVERSO_CHEFE_SERVIDOR <- ifelse(
      !campo_vazio(individuo$AFA000) & igual_codigo(individuo$IND0040, 1),
      1,
      0
    )
    
    chefes_por_agregado <- individuo %>%
      mutate(
        .universo_chefe = LISTAGEM_UNIVERSO_CHEFE_SERVIDOR == 1,
        .eh_chefe = .universo_chefe & igual_codigo(IND0060, 1)
      ) %>%
      filter(!campo_vazio(AFA000), .universo_chefe) %>%
      group_by(AFA000) %>%
      summarise(
        qtd_chefes = sum(.eh_chefe, na.rm = TRUE),
        .groups = "drop"
      )
    
    agregados_sem_chefe <- chefes_por_agregado %>%
      filter(qtd_chefes == 0)
    
    if (nrow(agregados_sem_chefe) > 0) {
      ids <- which(
        as.character(individuo$AFA000) %in% as.character(agregados_sem_chefe$AFA000) &
          individuo$LISTAGEM_UNIVERSO_CHEFE_SERVIDOR == 1
      )
      
      adicionar_falha_listagem(
        ids,
        "IND0060",
        "Agregado sem chefe declarado",
        "Entre os residentes habituais do agregado, deve existir exatamente uma pessoa com IND0060=1 chefe do agregado.",
        "Crítica"
      )
    }
    
    agregados_mais_de_um_chefe <- chefes_por_agregado %>%
      filter(qtd_chefes > 1)
    
    if (nrow(agregados_mais_de_um_chefe) > 0) {
      ids <- which(
        as.character(individuo$AFA000) %in% as.character(agregados_mais_de_um_chefe$AFA000) &
          individuo$LISTAGEM_UNIVERSO_CHEFE_SERVIDOR == 1 &
          igual_codigo(individuo$IND0060, 1)
      )
      
      adicionar_falha_listagem(
        ids,
        "IND0060",
        "Agregado com mais de um chefe declarado",
        "Entre os residentes habituais do agregado, existe mais de uma pessoa com IND0060=1 chefe do agregado.",
        "Crítica"
      )
    }
    
    if ("IND0010" %in% names(individuo)) {
      primeira_pessoa_residente <- individuo %>%
        mutate(
          .linha_original = row_number(),
          .ordem_num = converter_numero_local(IND0010),
          .ordem_ordenacao = ifelse(is.na(.ordem_num), .linha_original, .ordem_num)
        ) %>%
        filter(!campo_vazio(AFA000), LISTAGEM_UNIVERSO_CHEFE_SERVIDOR == 1) %>%
        group_by(AFA000) %>%
        arrange(.ordem_ordenacao, .linha_original, .by_group = TRUE) %>%
        slice(1) %>%
        ungroup()
      
      if (nrow(primeira_pessoa_residente) > 0) {
        ids <- primeira_pessoa_residente$.linha_original[
          !igual_codigo(primeira_pessoa_residente$IND0060, 1)
        ]
        
        adicionar_falha_listagem(
          ids,
          "IND0060",
          "Primeira pessoa residente do agregado não é chefe",
          "A primeira pessoa residente habitual listada no agregado deveria ser o chefe do agregado familiar, conforme crítica do XML da listagem.",
          "Crítica"
        )
      }
    }
  }
  
  # Atualizar objetos em memória.
  bases$individuo <- individuo
}


# ------------------------------------------------------------
# 13. Resumo das falhas da listagem
# ------------------------------------------------------------



# Remapear id_registro para a linha da base original antes da padronização e gravação.
# As regras foram avaliadas somente nos alojamentos comuns, mas a marcação da base
# deve usar os índices originais da tabela individuo completa.
falhas_listagem <- remapear_id_registro_para_base_original_local(
  falhas_listagem,
  individuo
)

individuo_analise_listagem_13 <- individuo

# ------------------------------------------------------------
# Padronizar falhas com dicionário de regras de validação
# ------------------------------------------------------------
# A partir deste ponto, cada falha recebe um identificador único de regra
# e a coluna regra passa a exibir: CODIGO - descrição da regra.
# A coluna variavel passa a exibir: VARIAVEL (descrição da variável),
# quando a descrição existir no dicionário SAR.

if (exists("padronizar_falhas_com_dicionario_regras")) {
  falhas_listagem <- padronizar_falhas_com_dicionario_regras(
    falhas_listagem,
    "individuo_listagem",
    "13_validar_listagem_no_individuo.R"
  )
}
resumo_falhas_listagem <- falhas_listagem %>%
  group_by(variavel, regra, detalhe, gravidade) %>%
  summarise(ocorrencias = n(), .groups = "drop") %>%
  arrange(desc(ocorrencias), variavel)

if (nrow(resumo_falhas_listagem) == 0) {
  resumo_falhas_listagem <- data.frame(
    variavel = character(),
    regra = character(),
    detalhe = character(),
    gravidade = character(),
    ocorrencias = integer(),
    stringsAsFactors = FALSE
  )
}

falhas_por_gravidade <- falhas_listagem %>%
  group_by(gravidade) %>%
  summarise(ocorrencias = n(), .groups = "drop") %>%
  arrange(desc(ocorrencias))

if (nrow(falhas_por_gravidade) == 0) {
  falhas_por_gravidade <- data.frame(
    gravidade = character(),
    ocorrencias = integer(),
    stringsAsFactors = FALSE
  )
}


# ------------------------------------------------------------
# 14. Salvar resultados em CSV
# ------------------------------------------------------------

arquivo_falhas_listagem <- file.path(
  pasta_falhas,
  paste0("falhas_listagem_no_individuo.csv")
)

arquivo_resumo_listagem <- file.path(
  pasta_resumos,
  paste0("resumo_falhas_listagem_no_individuo.csv")
)

arquivo_html_listagem <- file.path(
  pasta_relatorios,
  paste0("relatorio_falhas_listagem_no_individuo.html")
)

write_csv2(falhas_listagem, arquivo_falhas_listagem)
write_csv2(resumo_falhas_listagem, arquivo_resumo_listagem)

# Atualizar e persistir a base de validação da listagem no indivíduo.
# A gravação é feita sobre a base original completa, para não remover registros
# de alojamentos coletivos do RDS de validação. As falhas já foram remapeadas
# para os índices originais.
if (exists("atualizar_base_com_falhas_validacao") && exists("gravar_base_validacao")) {
  base_individuo_para_gravar_13 <- individuo_base_completa_antes_filtro_13

  if ("LINHA_ORIGINAL_VALIDACAO" %in% names(base_individuo_para_gravar_13)) {
    base_individuo_para_gravar_13$LINHA_ORIGINAL_VALIDACAO <- NULL
  }

  individuo_validacao_13 <- atualizar_base_com_falhas_validacao(
    base_individuo_para_gravar_13,
    falhas_listagem,
    "individuo"
  )

  individuo <- individuo_validacao_13
  if (exists("bases") && "individuo" %in% names(bases)) bases$individuo <- individuo
  gravar_base_validacao(individuo, "individuo")
}


# ------------------------------------------------------------
# 15. Gerar relatório HTML
# ------------------------------------------------------------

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
  
  paste(linhas, collapse = "\n")
}

limite_linhas_html <- 500
falhas_listagem_html <- head(falhas_listagem, limite_linhas_html)

base_relatorio_listagem_13 <- if (exists("individuo_analise_listagem_13")) individuo_analise_listagem_13 else individuo

total_registros_individuo <- nrow(base_relatorio_listagem_13)
total_falhas_listagem <- nrow(falhas_listagem)
total_tipos_falha <- nrow(resumo_falhas_listagem)
total_falhas_criticas <- sum(falhas_listagem$gravidade == "Crítica", na.rm = TRUE)
total_falhas_xml <- sum(falhas_listagem$gravidade == "Falha conhecida XML/APK", na.rm = TRUE)

total_residentes <- ifelse("LISTAGEM_RESIDENTE_SERVIDOR" %in% names(base_relatorio_listagem_13), sum(base_relatorio_listagem_13$LISTAGEM_RESIDENTE_SERVIDOR == 1, na.rm = TRUE), NA)
total_visitantes <- ifelse("LISTAGEM_VISITANTE_SERVIDOR" %in% names(base_relatorio_listagem_13), sum(base_relatorio_listagem_13$LISTAGEM_VISITANTE_SERVIDOR == 1, na.rm = TRUE), NA)
total_fora_universo <- ifelse("LISTAGEM_FORA_UNIVERSO_INDIVIDUO_SERVIDOR" %in% names(base_relatorio_listagem_13), sum(base_relatorio_listagem_13$LISTAGEM_FORA_UNIVERSO_INDIVIDUO_SERVIDOR == 1, na.rm = TRUE), NA)

html_listagem <- paste0(
  "<!DOCTYPE html>
<html lang='pt'>
<head>
<meta charset='UTF-8'>
<title>Relatório de Falhas - Listagem de Indivíduos</title>
<style>
  body { font-family: Arial, Helvetica, sans-serif; margin: 28px; background-color: #f5f7fb; color: #222; }
  h1 { color: #12355b; margin-bottom: 4px; }
  h2 { color: #12355b; margin-top: 28px; border-bottom: 2px solid #d8e2ef; padding-bottom: 6px; }
  .subtitulo { color: #555; margin-top: 0; margin-bottom: 22px; }
  .cards { display: flex; gap: 14px; flex-wrap: wrap; margin-bottom: 20px; }
  .card { background: white; border-radius: 10px; padding: 16px 18px; box-shadow: 0 2px 8px rgba(0,0,0,0.08); min-width: 180px; border-left: 6px solid #2f5f98; }
  .card.problema { border-left-color: #b00020; }
  .card.alerta { border-left-color: #b8860b; }
  .card.xml { border-left-color: #6f42c1; }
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

<h1>Relatório de Falhas - Listagem de Indivíduos</h1>
<p class='subtitulo'>Validação diária RGPH4 | Execução: ", escapar_html(as.character(data_hora_execucao)), " | ID: ", escapar_html(id_execucao), "</p>

<div class='cards'>
  <div class='card'><div class='numero'>", total_registros_individuo, "</div><div class='rotulo'>Registros em individuo.csv</div></div>
  <div class='card problema'><div class='numero'>", total_falhas_listagem, "</div><div class='rotulo'>Falhas encontradas</div></div>
  <div class='card problema'><div class='numero'>", total_falhas_criticas, "</div><div class='rotulo'>Falhas críticas</div></div>
  <div class='card xml'><div class='numero'>", total_falhas_xml, "</div><div class='rotulo'>Falhas conhecidas XML/APK</div></div>
  <div class='card'><div class='numero'>", escapar_html(total_residentes), "</div><div class='rotulo'>Residentes</div></div>
  <div class='card'><div class='numero'>", escapar_html(total_visitantes), "</div><div class='rotulo'>Visitantes</div></div>
  <div class='card alerta'><div class='numero'>", escapar_html(total_fora_universo), "</div><div class='rotulo'>Fora do universo individual</div></div>
</div>

<div class='nota'>
Este relatório valida a parte de listagem dentro de individuo.csv somente para alojamentos comuns. Registros com INACOL=1 foram excluídos da análise e variáveis com prefixo INU foram descartadas neste script. A regra mais crítica em monitoramento é IND0040=2 e IND0050=2 com abertura indevida do questionário individual completo.
</div>

<h2>Resumo por gravidade</h2>
<table>
  <tr><th>Gravidade</th><th>Ocorrências</th></tr>
  ", gerar_linhas_tabela(falhas_por_gravidade, c("gravidade", "ocorrencias"), "Nenhuma falha por gravidade."), "
</table>

<h2>Resumo por regra</h2>
<table>
  <tr><th>Variável</th><th>Regra</th><th>Detalhe</th><th>Gravidade</th><th>Ocorrências</th></tr>
  ", gerar_linhas_tabela(resumo_falhas_listagem, c("variavel", "regra", "detalhe", "gravidade", "ocorrencias"), "Nenhuma falha encontrada para este módulo."), "
</table>

<h2>Falhas detalhadas</h2>
<p class='subtitulo'>Mostrando no máximo ", limite_linhas_html, " linhas. Para a lista completa, usar o CSV detalhado.</p>
<table>
  <tr>
    <th>ID</th>
    <th>Região</th>
    <th>Setor</th>
    <th>DR</th>
    <th>Alojamento</th>
    <th>Agregado</th>
    <th>Indivíduo</th>
    <th>Ordem</th>
    <th>Variável</th>
    <th>Regra</th>
    <th>Detalhe</th>
    <th>Gravidade</th>
  </tr>
  ", gerar_linhas_tabela(
    falhas_listagem_html,
    c("id_registro", "COD_REGIAO", "COD_SETOR", "COD_DR", "ALA000", "AFA000", "INA000", "IND0010", "variavel", "regra", "detalhe", "gravidade"),
    "Nenhuma falha detalhada encontrada."
  ), "
</table>

<p class='rodape'>
CSV detalhado: ", escapar_html(arquivo_falhas_listagem), "<br>
CSV resumo: ", escapar_html(arquivo_resumo_listagem), "<br>
HTML: ", escapar_html(arquivo_html_listagem), "
</p>

</body>
</html>"
)

writeLines(html_listagem, arquivo_html_listagem, useBytes = TRUE)


# ------------------------------------------------------------
# 16. Mensagem final
# ------------------------------------------------------------

if (exists("opcoes_execucao")) {
  mostrar_msg <- isTRUE(opcoes_execucao$mostrar_mensagens_console)
} else {
  mostrar_msg <- TRUE
}

if (mostrar_msg) {
  cat("============================================================\n")
  cat("Validação da listagem de indivíduos concluída\n")
  cat("ID da execução nos arquivos:", id_execucao, "\n")
  cat("Total de falhas registradas:", nrow(falhas_listagem), "\n")
  cat("Falhas detalhadas:", arquivo_falhas_listagem, "\n")
  cat("Resumo CSV:", arquivo_resumo_listagem, "\n")
  cat("Relatório HTML:", arquivo_html_listagem, "\n")
  cat("============================================================\n")
}
