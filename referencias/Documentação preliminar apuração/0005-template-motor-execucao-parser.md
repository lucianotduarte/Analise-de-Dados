# RDM 0005: Especificação Técnica do Motor de Execução Dinâmica (YAML para data.table)

**Status:** Aprovado  
**Data:** 27/06/2026  
**Autor:** Equipe Técnica de Tratamento de Dados - RGPH-4  
**Projeto:** Quarto Recenseamento Geral da População e Habitação da Guiné-Bissau  

---

## 1. Objetivo Técnico
Este documento estabelece o padrão de codificação para o script `01_correcoes_deterministicas.R`. Ele serve como guia de referência (template) para que o interpretador de IA gere regras de consistência em formato YAML que sejam 100% compatíveis com o motor de metaprogramação vetorizada do R, utilizando o pacote `data.table`.

O motor deve ler uma string de texto contendo a expressão lógica (vinda do YAML) e executá-la *in-place* na memória RAM do servidor de 64 GB, gerando simultaneamente a tabela de logs em lote (*Bulk Append*) para o MySQL.

---

## 2. O Molde do Código R (Sintaxe Padrão)

Toda regra gerada para o Bloco I (ou blocos subsequentes) deve ser capaz de ser processada pelo bloco de código padrão abaixo. A IA deve usar este exato ecossistema para testar a validade das expressões sugeridas.

```r
library(data.table)
library(yaml)
library(here)

# 1. SIMULAÇÃO DA BASE IN-MEMORY (Exemplo de Microdado Bruto Válido)
# Na produção, este dado virá da união hierárquica do MySQL via 'here'
base_individuos <- data.table(
  id_ind       = c("101010101", "101010102", "101010103"),
  id_agr       = c("1010101", "1010101", "1010101"),
  id_alj       = c("10101", "10101", "10101"),
  id_edi       = c("101", "101", "101"),
  p01_relacao  = c(1, 2, 3),      # 1=Chefe, 2=Cônjuge, 3=Filho
  p02_sexo     = c(1, 2, 1),      # 1=Homem, 2=Mulher
  p03_idade    = c(10, 34, 8),    # O Chefe (linha 1) tem uma inconsistência: 10 anos!
  f_p03_idade  = c("LIMPO", "LIMPO", "LIMPO") # Flag de auditoria da variável
)

# 2. CARREGAMENTO DOS METADADOS DE REGRAS (Simulação do Parser YAML)
# Na produção, lerá o arquivo: here("regras", "02_demografia_basica.yml")
regras_yaml <- yaml.load('
- id: REG_DEM_001
  titulo: "Idade mínima para o Chefe de Agregado"
  expressao_r: "p01_relacao == 1 & p03_idade < 15"
  variavel_alvo: "p03_idade"
  flag_erro: "ERR_CHEFE_MENOR"
')

# 3. O MOTOR DE METAPROGRAMAÇÃO (Loop Dinâmico Vetorizado)
# Criar estrutura vazia para acumular logs em lote (Bulk Insert)
tabela_movimentos_lote <- data.table()

for (regra in regras_yaml) {
  
  # Extração dos parâmetros textuais do YAML
  condicao_texto <- regra$expressao_r
  variavel_alvo  <- regra$variavel_alvo
  flag_erro      <- regra$flag_erro
  id_regra       <- regra$id
  
  # Conversão da string de texto em expressão executável pelo data.table
  expressao_logica <- parse(text = condicao_texto)
  
  # Identificar linhas que violam a regra (Vetorização instantânea na RAM)
  linhas_afetadas <- base_individuos[eval(expressao_logica)]
  
  if (nrow(linhas_afetadas) > 0) {
    
    # Capturar metadados das linhas afetadas para a tabela de movimentos do MySQL
    logs_regra <- linhas_afetadas[, .(
      id_edi             = id_edi,
      id_alj             = id_alj,
      id_agr             = id_agr,
      id_ind             = id_ind,
      nome_tabela        = "tb_individuo",
      nome_coluna        = variavel_alvo,
      valor_antigo       = as.character(.SD[[variavel_alvo]]), # Dynamic column selection
      valor_novo         = "NA", # Fica como NA para a triagem ou Hot-Deck decidir
      tipo_correcao      = "DETERMINISTICA",
      id_versao_regra    = id_regra
    )]
    
    # Acumular no lote de escrita
    tabela_movimentos_lote <- rbind(tabela_movimentos_lote, logs_regra)
    
    # Modificação IN-PLACE da flag na base principal (Consumo Zero de cópia de RAM)
    coluna_flag <- paste0("f_", variavel_alvo)
    base_individuos[eval(expressao_logica), (coluna_flag) := flag_erro]
  }
}

# 4. DIAGNÓSTICO DO PROCESSO
print("=== REGISTROS DE ERROS ACUMULADOS PARA BULK INSERT NO MYSQL ===")
print(tabela_movimentos_lote)

print("=== BASE PRINCIPAL MODIFICADA IN-PLACE (RAM) ===")
print(base_individuos)