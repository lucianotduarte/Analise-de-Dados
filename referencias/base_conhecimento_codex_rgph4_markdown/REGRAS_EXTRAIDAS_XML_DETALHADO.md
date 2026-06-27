# Extração Detalhada das Regras dos XMLs do RGPH4

## 1. Objetivo deste documento

Este documento registra, de forma detalhada, a metodologia definida para a extração, interpretação e transformação das regras existentes nos XMLs dos questionários CAPI do RGPH4 em regras operacionais de validação, preenchimento, salto, universo, não resposta e não se aplica.

O objetivo é permitir que um agente de código, como Codex, Claude Code, Cursor, Windsurf ou Cline, consiga implementar, revisar ou corrigir os scripts de extração das regras dos XMLs sem precisar reler a conversa original.

Este documento deve ser usado especialmente para orientar os scripts:

```text
20b_varrer_xmls_regras_candidatas.R
20c_criar_dicionario_plausibilidade.R
20d_consolidar_regras_codificacao.R
21_preparar_base_validos_plausibilidade.R
```

A extração das regras dos XMLs não deve ser tratada como uma simples leitura de nomes de variáveis. O XML contém a estrutura de fluxo do questionário, e é nele que estão os elementos necessários para decidir:

```text
quem deve responder cada pergunta;
quando uma variável deve estar preenchida;
quando um campo em branco é erro;
quando um campo em branco é não se aplica;
quando uma variável está preenchida fora do universo;
quais saltos/bypass afetam cada pergunta;
quais variáveis precedentes determinam o preenchimento.
```

---

## 2. Princípio metodológico central

A lógica metodológica definida é:

```text
Se a variável está dentro do universo de aplicação:
    se está em branco/nula -> falha de completude / não resposta.

Se a variável está fora do universo de aplicação:
    se está em branco/nula -> correto / não se aplica.
    se está preenchida -> preenchimento fora do universo.

Se a variável está preenchida:
    verificar se o valor pertence ao domínio válido do dicionário.

Se a regra envolve outra variável:
    verificar consistência, coerência ou plausibilidade.
```

Portanto, o XML deve ser usado para distinguir:

```text
branco por falha de preenchimento
versus
branco porque a pergunta não se aplicava
```

Esse é o ponto fundamental da extração dos XMLs.

---

## 3. Diferença entre dicionário e XML

O dicionário original informa:

```text
módulo;
tabela;
variável técnica;
question;
descrição;
tipo;
tamanho;
categorias;
códigos válidos;
rótulos;
campos abertos associados.
```

O XML informa a lógica do questionário:

```text
ordem das perguntas;
qitem id;
condições de entrada;
saltos;
bypass;
regras de fluxo;
regras de visibilidade;
dependências de preenchimento;
destinos de salto;
variáveis precedentes.
```

A extração das regras deve combinar os dois:

```text
dicionário = metadados e domínio da variável;
XML = universo e fluxo da variável.
```

A regra operacional final deve conter ambos:

```text
variável técnica + question + descrição + universo + expressão lógica da falha.
```

---

## 4. Scripts envolvidos no pipeline

A lógica de extração dos XMLs está inserida no pipeline de plausibilidade e validação:

```text
20 / 20b / 20c / 20d -> 21 -> 22 / 22b -> 23-27
```

### 4.1 Script 20b

Função principal:

```text
varrer os XMLs;
identificar variáveis;
identificar qitem id;
identificar regras de entrada;
identificar saltos/bypass;
identificar variáveis precedentes;
produzir expressões candidatas de universo;
produzir regras candidatas de preenchimento.
```

Saídas esperadas:

```text
varredura_individuo_regras_candidatas_universo.rds
varredura_agregado_regras_candidatas_universo.rds
varredura_alojamento_regras_candidatas_universo.rds
varredura_edificio_regras_candidatas_universo.rds
varredura_<modulo>_regras_candidatas_universo.rds
```

### 4.2 Script 20c

Função principal:

```text
combinar dicionário original + regras extraídas dos XMLs;
criar dicionário de plausibilidade;
classificar variáveis segundo tipo, domínio, universo e regras de preenchimento.
```

Saída esperada:

```text
dicionario_plausibilidade.rds
```

### 4.3 Script 20d

Função principal:

```text
consolidar regras de codificação;
consolidar regras de não resposta;
consolidar regras de não se aplica;
consolidar regras de valores inválidos;
gerar arquivo final de regras de codificação/plausibilidade.
```

Saída esperada:

```text
regras_codificacao_plausibilidade.rds
```

### 4.4 Script 21

Função principal:

```text
preparar as bases para validação;
aplicar recodificações;
classificar valores válidos, inválidos, não resposta e não se aplica;
gravar bases recodificadas.
```

Saídas esperadas:

```text
base_validos_plausibilidade.rds
base_validos_plausibilidade.csv
base_validos_plausibilidade.xlsx
bases_recodificadas/
relatorio_preparacao_base_validos_plausibilidade.xlsx
```

---

## 5. O que deve ser extraído de cada item do XML

Para cada item/pergunta/variável encontrada no XML, o script de varredura deve tentar extrair:

```text
módulo;
nome técnico da variável;
question;
descrição/label;
tipo;
categorias;
qitem id;
posição no fluxo;
condição de entrada;
condição de salto;
condição de bypass;
destino do salto;
variáveis precedentes;
expressão de universo candidata;
expressão de preenchimento obrigatório;
expressão de não resposta;
expressão de não se aplica;
expressão de preenchimento fora do universo;
observações de revisão.
```

O `qitem id` é fundamental para interpretar a posição da variável no fluxo e associar corretamente saltos a perguntas afetadas.

---

## 6. Importância do `qitem id`

Foi decidido que o script `20b` deve considerar o campo `qitem id`.

Motivo:

```text
sem o qitem id, uma condição de salto pode ser associada à pergunta errada;
a ordem das perguntas é fundamental para saber quais variáveis são afetadas por um salto;
saltos/bypass atuam sobre blocos posteriores do questionário.
```

O `qitem id` deve ser usado para:

```text
ordenar as perguntas;
identificar precedência;
determinar quais variáveis estão entre a origem e o destino de um salto;
inferir quais variáveis deixam de ser aplicáveis quando o salto ocorre;
montar variáveis_precedentes.
```

---

## 7. Tipos de variáveis segundo o fluxo

Cada variável extraída do XML deve ser classificada em uma das seguintes categorias operacionais:

### 7.1 Variável universal

Variável sem condição anterior de entrada e sem salto anterior que a torne condicional.

Interpretação:

```text
deve estar preenchida para todos os registros do módulo com STATUS = 1.
```

Exemplo:

```text
AF-01 no módulo agregado, quando aplicada a todos os agregados.
```

Regra geral:

```sql
STATUS = 1
AND (
  VARIAVEL IS NULL
  OR TRIM(CAST(VARIAVEL AS CHAR)) = ''
)
```

### 7.2 Variável condicional

Variável que só deve ser preenchida quando uma condição anterior é verdadeira.

Exemplo:

```text
IND0163 aplicada somente para visitantes.
```

Regra geral:

```sql
STATUS = 1
AND CONDICAO_DE_ENTRADA
AND (
  VARIAVEL IS NULL
  OR TRIM(CAST(VARIAVEL AS CHAR)) = ''
)
```

### 7.3 Variável pulada por salto/bypass

Variável que pode estar vazia corretamente quando o fluxo salta para outra pergunta.

Regra de não se aplica:

```text
se a condição de entrada é falsa, campo em branco é correto.
```

Regra de preenchimento fora do universo:

```sql
STATUS = 1
AND NOT (CONDICAO_DE_ENTRADA)
AND VARIAVEL IS NOT NULL
AND TRIM(CAST(VARIAVEL AS CHAR)) <> ''
```

### 7.4 Variável de texto aberto complementar

Variável do tipo “especifique”, “outro”, “qual?”, etc.

Regra:

```text
só deve ser preenchida quando a categoria correspondente for selecionada.
```

Exemplo:

```text
EDA003 = 2 exige preenchimento de EDA003B.
```

Expressão:

```sql
STATUS = 1
AND TRIM(CAST(EDA003 AS CHAR)) = '2'
AND (
  EDA003B IS NULL
  OR TRIM(CAST(EDA003B AS CHAR)) = ''
)
```

### 7.5 Variável derivada

Variável calculada a partir de outras variáveis.

Exemplo:

```text
IDADE_INDIVIDUO_EM_ANOS
```

A regra de completude depende da existência correta dos insumos ou do cálculo. Deve ser documentada separadamente.

### 7.6 Variável de sistema/metadado

Identificadores, timestamps, chaves e variáveis técnicas.

Nem todas seguem fluxo CAPI, mas podem ter regras estruturais.

Exemplo:

```sql
STATUS = 1
AND (
  ID IS NULL
  OR TRIM(CAST(ID AS CHAR)) = ''
)
```

---

## 8. Conceito de universo

O universo é a condição que define quem deve responder uma pergunta.

Pergunta operacional:

```text
Quem deve responder esta variável?
```

Exemplo:

```text
Sexo em indivíduo particular:
STATUS = 1 AND INACOL = 0
```

Exemplo:

```text
Pergunta de visitante:
STATUS = 1 AND INACOL = 0 AND IND0040 = 2 AND IND0050 = 1
```

Exemplo:

```text
Fecundidade:
STATUS = 1 AND INACOL = 0 AND IND0030 = 2 AND IDADE_INDIVIDUO_EM_ANOS >= 12
```

O universo deve ser registrado no catálogo na coluna:

```text
DEPENDENCIA_PREENCHIMENTO_VERIFICACAO
```

---

## 9. Conceito de salto

Salto é a lógica que direciona o fluxo para outra pergunta, pulando variáveis intermediárias.

Pergunta operacional:

```text
Para onde o fluxo vai depois de determinada resposta?
Quais perguntas deixam de ser aplicáveis?
```

Exemplo:

```text
Se IND0350 = 1, a pessoa trabalhou.
As perguntas seguintes de procura/cobertura de trabalho podem ser puladas.
```

O salto não é igual ao universo. Ele ajuda a definir quais variáveis deixam de ser obrigatórias.

---

## 10. Diferença entre universo e salto

| Conceito | Pergunta que responde | Uso na validação |
|---|---|---|
| Universo | Quem deve responder? | Define quando campo em branco é falha |
| Salto | Para onde o fluxo vai? | Define quais perguntas são puladas |
| Bypass | Que bloco é ignorado? | Define variáveis não aplicáveis |
| Fora do universo | Quem não deveria responder? | Campo preenchido vira alerta/falha |

Regra prática:

```text
universo verdadeiro + variável vazia = não resposta/falha;
universo falso + variável vazia = não se aplica;
universo falso + variável preenchida = preenchimento fora do universo.
```

---

## 11. Tratamento de TRUE

Um problema identificado foi a presença de expressões como:

```text
regras_entrada_xml = TRUE
regras_salto_bypass_xml = TRUE || ([VISITA] n.eq 1)
expressao_universo_candidata = !(TRUE || (VISITA == 1))
```

Esse resultado é incorreto porque:

```text
TRUE || qualquer condição = TRUE
!(TRUE) = FALSE
```

Isso pode anular indevidamente o universo de uma variável.

### Decisão metodológica

```text
TRUE isolado significa ausência de restrição.
TRUE deve ser descartado quando houver outra condição informativa.
TRUE não deve destruir a regra.
```

### Regra para implementação

Se a expressão contém `TRUE` junto com outras condições, o script deve simplificar:

```text
TRUE AND X -> X
X AND TRUE -> X
TRUE OR X -> revisar contexto; não assumir automaticamente TRUE se X veio de salto/bypass informativo
```

Especialmente em regras de salto/bypass, `TRUE || condição` deve ser analisado com cuidado, porque pode indicar erro na montagem da expressão.

---

## 12. Tratamento de VISITA

A variável ou condição `VISITA` foi identificada como relevante para definir universo.

### Decisão metodológica

```text
VISITA não deve ser descartada automaticamente.
VISITA != 1 deve ser mantida quando fizer parte do universo real da variável.
VISITA = 1 deve ser mantida quando a pergunta for específica de visitantes.
```

Exemplo de universo que deve preservar VISITA:

```sql
STATUS = 1
AND INACOL = 0
AND VISITA != 1
```

Exemplo de universo para visitantes:

```sql
STATUS = 1
AND INACOL = 0
AND VISITA = 1
```

O erro detectado no caso da variável `IND0220` mostrou que a regra de `VISITA` não pode ser eliminada por simplificação automática incorreta.

---

## 13. Caso problemático: IND0220

Foi identificado um problema na extração da regra da variável `IND0220`.

A saída incorreta era:

```text
regras_entrada_xml = TRUE
regras_salto_bypass_xml = TRUE || ([VISITA] n.eq 1)
expressao_universo_candidata = !(TRUE || (VISITA == 1))
```

Isso estava errado porque produzia:

```text
expressão de universo sempre falsa
```

### Decisão tomada

A regra correta deve preservar a condição substantiva associada a `VISITA`.

O script deve:

```text
descartar TRUE quando for apenas ausência de restrição;
preservar VISITA quando ela atua como condição de fluxo;
não criar universo = FALSE por causa de TRUE || condição.
```

---

## 14. Conversão de operadores do XML

As expressões do XML podem usar sintaxe própria. O script deve converter para R e/ou SQL.

### 14.1 Conversão conceitual

| XML / lógica original | R | SQL |
|---|---|---|
| `[VAR] n.eq 1` | `VAR == 1` | `VAR = 1` |
| `[VAR] n.ne 1` | `VAR != 1` | `VAR <> 1` |
| `[VAR] n.ge 5` | `VAR >= 5` | `VAR >= 5` |
| `[VAR] n.gt 5` | `VAR > 5` | `VAR > 5` |
| `[VAR] n.le 5` | `VAR <= 5` | `VAR <= 5` |
| `[VAR] n.lt 5` | `VAR < 5` | `VAR < 5` |
| `and` | `&` | `AND` |
| `or` | `|` | `OR` |
| `not` | `!` | `NOT` |

### 14.2 Conversão robusta para SQL

Quando houver possibilidade de campo texto/número/branco, usar:

```sql
TRIM(CAST(VAR AS CHAR)) = '1'
```

Para MySQL:

```sql
CAST(... AS CHAR)
```

Para SQLite/sqldf:

```sql
CAST(... AS TEXT)
```

---

## 15. Conversão XML para R

Exemplo XML:

```text
[IND0040] n.eq 2 and [IND0050] n.eq 1
```

Expressão R simples:

```r
IND0040 == 2 & IND0050 == 1
```

Expressão R robusta:

```r
trimws(as.character(IND0040)) == "2" &
trimws(as.character(IND0050)) == "1"
```

Essa forma é útil quando os dados podem vir como texto, número ou com espaços.

---

## 16. Conversão XML para SQL

Exemplo XML:

```text
[IND0040] n.eq 2 and [IND0050] n.eq 1
```

Expressão SQL robusta:

```sql
TRIM(CAST(IND0040 AS CHAR)) = '2'
AND TRIM(CAST(IND0050 AS CHAR)) = '1'
```

Se o tipo for confiável e houver preocupação com performance:

```sql
IND0040 = 2
AND IND0050 = 1
```

Mas para catálogo de regras, a forma robusta com `TRIM(CAST(...))` foi considerada mais segura.

---

## 17. Filtro geral por STATUS

Todas as regras devem considerar inicialmente apenas:

```sql
STATUS = 1
```

Interpretação:

```text
questionário completo/finalizado.
```

Demais status serão tratados posteriormente:

```text
0 = não iniciado;
2 e 3 = incompleto;
4 = questionário de indivíduo com apenas lista de indivíduos completa.
```

Portanto, toda expressão de regra extraída do XML deve receber como prefixo:

```sql
STATUS = 1
```

salvo regras específicas de diagnóstico de status.

---

## 18. Tratamento de INACOL no módulo indivíduo

A tabela `individuo` contém indivíduos de alojamentos particulares e coletivos.

### 18.1 Variáveis IND

Regras das variáveis `IND...` devem ser aplicadas somente a:

```sql
STATUS = 1
AND INACOL = 0
```

Interpretação:

```text
indivíduo em alojamento particular.
```

### 18.2 Variáveis INU

Regras das variáveis `INU...` devem ser aplicadas somente a:

```sql
STATUS = 1
AND INACOL = 1
```

Interpretação:

```text
indivíduo em alojamento coletivo.
```

### 18.3 Decisão para o script 20b

O script 20b deve incorporar essa diferença já na extração das regras do XML de indivíduo:

```text
variável com prefixo IND -> adicionar INACOL = 0;
variável com prefixo INU -> adicionar INACOL = 1.
```

---

## 19. Regra de população residente

Para algumas análises de indivíduo, especialmente dashboard e completude de variáveis de residentes, foi decidido aplicar:

```sql
IND0040 = 1
```

Interpretação:

```text
população residente.
```

Mas isso não deve ser aplicado universalmente a todas as regras, porque existem variáveis específicas de visitantes.

Exemplo de visitante:

```sql
IND0040 = 2
AND IND0050 = 1
```

Portanto, o Codex deve diferenciar:

```text
regras gerais de pessoa residente;
regras específicas de visitante;
regras de listagem;
regras de coletivos.
```

---

## 20. Variáveis de visitantes

As variáveis:

```text
IND0163
IND0164
IND0165
```

foram tratadas como aplicáveis somente a visitantes.

Universo:

```sql
STATUS = 1
AND INACOL = 0
AND TRIM(CAST(IND0040 AS CHAR)) = '2'
AND TRIM(CAST(IND0050 AS CHAR)) = '1'
```

Regra de falha para uma variável de visitante:

```sql
STATUS = 1
AND INACOL = 0
AND TRIM(CAST(IND0040 AS CHAR)) = '2'
AND TRIM(CAST(IND0050 AS CHAR)) = '1'
AND (
  IND0163 IS NULL
  OR TRIM(CAST(IND0163 AS CHAR)) = ''
)
```

---

## 21. Variável IN-80 / IND0350

A variável:

```text
IND0350
question = IN-80
```

corresponde à pergunta de trabalho:

```text
Trabalhou pelo menos 1 hora mediante remuneração em dinheiro ou em natureza.
```

Universo discutido:

```sql
STATUS = 1
AND INACOL = 0
AND CAST(IDADE_INDIVIDUO_EM_ANOS AS DECIMAL(10,2)) >= 5
```

Regra de completude:

```sql
STATUS = 1
AND INACOL = 0
AND CAST(IDADE_INDIVIDUO_EM_ANOS AS DECIMAL(10,2)) >= 5
AND (
  IND0350 IS NULL
  OR TRIM(CAST(IND0350 AS CHAR)) = ''
)
```

Regra de preenchimento fora do universo:

```sql
STATUS = 1
AND INACOL = 0
AND CAST(IDADE_INDIVIDUO_EM_ANOS AS DECIMAL(10,2)) < 5
AND IND0350 IS NOT NULL
AND TRIM(CAST(IND0350 AS CHAR)) <> ''
```

Regra de valor inválido:

```sql
STATUS = 1
AND INACOL = 0
AND CAST(IDADE_INDIVIDUO_EM_ANOS AS DECIMAL(10,2)) >= 5
AND IND0350 IS NOT NULL
AND TRIM(CAST(IND0350 AS CHAR)) <> ''
AND TRIM(CAST(IND0350 AS CHAR)) NOT IN ('1', '2')
```

---

## 22. Variável IN-81.04 / IND0364

A variável:

```text
IND0364
question = IN-81.04
```

A coluna `question` deve aparecer exatamente como no dicionário.

Não usar rótulos reconstruídos como:

```text
IN-81 / item IND0364
```

Universo discutido:

```sql
STATUS = 1
AND INACOL = 0
AND CAST(IDADE_INDIVIDUO_EM_ANOS AS DECIMAL(10,2)) >= 5
AND TRIM(CAST(IND0350 AS CHAR)) = '2'
AND TRIM(CAST(IND0361 AS CHAR)) = '2'
AND TRIM(CAST(IND0362 AS CHAR)) = '2'
AND TRIM(CAST(IND0363 AS CHAR)) = '2'
```

Falha de completude:

```sql
STATUS = 1
AND INACOL = 0
AND CAST(IDADE_INDIVIDUO_EM_ANOS AS DECIMAL(10,2)) >= 5
AND TRIM(CAST(IND0350 AS CHAR)) = '2'
AND TRIM(CAST(IND0361 AS CHAR)) = '2'
AND TRIM(CAST(IND0362 AS CHAR)) = '2'
AND TRIM(CAST(IND0363 AS CHAR)) = '2'
AND (
  IND0364 IS NULL
  OR TRIM(CAST(IND0364 AS CHAR)) = ''
)
```

Mensagem:

```text
IN-81.04 (descrição conforme dicionário) não preenchida.
```

---

## 23. Variável IND0368

A variável `IND0368` foi usada como exemplo de completude condicional dentro da sequência de atividade econômica.

Universo:

```sql
STATUS = 1
AND INACOL = 0
AND CAST(IDADE_INDIVIDUO_EM_ANOS AS DECIMAL(10,2)) >= 5
AND TRIM(CAST(IND0350 AS CHAR)) = '2'
AND TRIM(CAST(IND0361 AS CHAR)) = '2'
AND TRIM(CAST(IND0362 AS CHAR)) = '2'
AND TRIM(CAST(IND0363 AS CHAR)) = '2'
AND TRIM(CAST(IND0364 AS CHAR)) = '2'
AND TRIM(CAST(IND0365 AS CHAR)) = '2'
AND TRIM(CAST(IND0366 AS CHAR)) = '2'
AND TRIM(CAST(IND0367 AS CHAR)) = '2'
```

Falha:

```sql
-- universo acima
AND (
  IND0368 IS NULL
  OR TRIM(CAST(IND0368 AS CHAR)) = ''
)
```

---

## 24. Condição de ocupado / trabalhando

Foi definida a condição de ocupado/trabalhando:

```sql
IND0350 = 1
OR IND0361 = 1
OR IND0362 = 1
OR IND0363 = 1
OR IND0364 = 1
OR IND0365 = 1
OR IND0366 = 1
OR IND0367 = 1
OR IND0368 = 1
OR IND0370 <= 8
```

Essa condição deve ser usada em:

```text
classificação de ocupados;
cálculo da força de trabalho;
regras de consistência da atividade econômica.
```

---

## 25. Pergunta IN-113

A pergunta:

```text
IN-113
```

foi associada às variáveis:

```text
IND0511
IND0512
```

Interpretação:

```text
filhos nascidos vivos que ainda estão vivos, por sexo.
```

Universo:

```sql
STATUS = 1
AND INACOL = 0
AND TRIM(CAST(IND0030 AS CHAR)) = '2'
AND CAST(IDADE_INDIVIDUO_EM_ANOS AS DECIMAL(10,2)) >= 12
AND TRIM(CAST(IND0480 AS CHAR)) = '1'
```

Regra para `IND0511`:

```sql
-- universo acima
AND (
  IND0511 IS NULL
  OR TRIM(CAST(IND0511 AS CHAR)) = ''
)
```

Regra para `IND0512`:

```sql
-- universo acima
AND (
  IND0512 IS NULL
  OR TRIM(CAST(IND0512 AS CHAR)) = ''
)
```

Regra de consistência:

```sql
STATUS = 1
AND INACOL = 0
AND TRIM(CAST(IND0030 AS CHAR)) = '2'
AND CAST(IDADE_INDIVIDUO_EM_ANOS AS DECIMAL(10,2)) >= 12
AND CAST(IND0511 AS DECIMAL(10,2)) + CAST(IND0512 AS DECIMAL(10,2)) > CAST(IND0490 AS DECIMAL(10,2))
```

Interpretação:

```text
filhos ainda vivos não podem exceder total de filhos nascidos vivos.
```

---

## 26. Regras de fecundidade

Universo geral:

```sql
STATUS = 1
AND INACOL = 0
AND TRIM(CAST(IND0030 AS CHAR)) = '2'
AND CAST(IDADE_INDIVIDUO_EM_ANOS AS DECIMAL(10,2)) >= 12
```

Variáveis principais:

```text
IND0480 = indicativo de ter tido filho nascido vivo;
IND0490 = total de filhos nascidos vivos;
IND0511 = filhos homens ainda vivos;
IND0512 = filhas mulheres ainda vivas.
```

Regra de plausibilidade discutida:

```text
Mulher de 20 a 24 anos com mais de 5 filhos nascidos vivos.
```

Expressão:

```sql
STATUS = 1
AND INACOL = 0
AND TRIM(CAST(IND0030 AS CHAR)) = '2'
AND CAST(IDADE_INDIVIDUO_EM_ANOS AS DECIMAL(10,2)) BETWEEN 20 AND 24
AND CAST(IND0490 AS DECIMAL(10,2)) > 5
```

---

## 27. Uso da coluna question

A coluna `question` deve ser usada exatamente como aparece no dicionário.

Exemplos:

```text
IND0030 -> IN-03
IND0364 -> IN-81.04
```

A mensagem para campo/supervisão deve seguir:

```text
[question] ([descrição]) [problema].
```

Exemplos:

```text
IN-03 (Sexo) não preenchido.
IN-81.04 (...) não preenchida.
IN-111 (Total de filhos nascidos vivos) elevado para a idade da mulher. Verificar.
```

---

## 28. Colunas do catálogo de regras

A extração dos XMLs deve alimentar o catálogo de regras com as seguintes colunas:

```text
ID_REGRA
MODULO
TABELA
VARIAVEL_TECNICA
QUESTION
DESCRICAO
TIPO_REGRA
DEPENDENCIA_PREENCHIMENTO_VERIFICACAO
VARIAVEIS_PRECEDENTES
EXPRESSAO_LOGICA_FALHA_CASO_SUSPEITO
EXPRESSAO_LOGICA_LITERAL
MENSAGEM_CAMPO_SUPERVISAO
ACAO_RECOMENDADA
CRITICIDADE
```

### 28.1 DEPENDENCIA_PREENCHIMENTO_VERIFICACAO

Deve conter o universo da variável.

Exemplo:

```sql
STATUS = 1 AND INACOL = 0
```

ou:

```sql
STATUS = 1
AND INACOL = 0
AND IND0040 = 2
AND IND0050 = 1
```

### 28.2 VARIAVEIS_PRECEDENTES

Deve listar as variáveis usadas para definir a dependência.

Exemplo:

```text
STATUS, INACOL, IND0040, IND0050
```

### 28.3 EXPRESSAO_LOGICA_FALHA_CASO_SUSPEITO

Deve conter a condição completa da falha.

Exemplo:

```sql
STATUS = 1
AND INACOL = 0
AND IND0040 = 2
AND IND0050 = 1
AND (
  IND0163 IS NULL
  OR TRIM(CAST(IND0163 AS CHAR)) = ''
)
```

### 28.4 EXPRESSAO_LOGICA_LITERAL

Deve explicar a regra em linguagem natural.

Exemplo:

```text
A regra é aplicada quando o questionário está completo, o indivíduo pertence a alojamento particular e é visitante segundo IND0040 = 2 e IND0050 = 1. A falha ocorre quando IND0163 está nula ou vazia.
```

---

## 29. Interpretação de campos em branco

Um campo é considerado não preenchido quando:

```sql
VARIAVEL IS NULL
OR TRIM(CAST(VARIAVEL AS CHAR)) = ''
```

Essa condição detecta:

```text
NULL;
string vazia;
campo preenchido apenas com espaços.
```

Em SQLite/sqldf usar:

```sql
CAST(VARIAVEL AS TEXT)
```

Em MySQL usar:

```sql
CAST(VARIAVEL AS CHAR)
```

---

## 30. Interpretação de campo preenchido

Um campo é considerado preenchido quando:

```sql
VARIAVEL IS NOT NULL
AND TRIM(CAST(VARIAVEL AS CHAR)) <> ''
```

Essa condição é usada para:

```text
preenchimento fora do universo;
verificação de valor inválido;
verificação de inconsistência.
```

---

## 31. Revisão de expressões com comentários

Durante a consolidação das regras, algumas expressões ficaram com comentários como:

```sql
STATUS = 1 AND /* regra conforme descrição: EDA003=2 exige preenchimento de EDA003B. */
```

Decisão:

```text
Nenhuma expressão final deve permanecer com comentário.
```

O comentário deve ser interpretado e convertido para condição operacional.

Exemplo:

```text
EDA003=2 exige preenchimento de EDA003B
```

vira:

```sql
STATUS = 1
AND TRIM(CAST(EDA003 AS CHAR)) = '2'
AND (
  EDA003B IS NULL
  OR TRIM(CAST(EDA003B AS CHAR)) = ''
)
```

A coluna `MENSAGEM_CAMPO_SUPERVISAO` pode ajudar a interpretar o comentário.

---

## 32. Padrão de ID das regras

Formato:

```text
AAA99999
```

Prefixos:

```text
EDI = Edifício
ALO = Alojamento
AGR = Agregado
IND = Indivíduo em alojamento particular
INU = Indivíduo em alojamento coletivo
EMI = Emigração
MOR = Mortalidade
TRV = Transversal
```

Exemplos:

```text
IND00001
INU00001
AGR00026
```

---

## 33. Criticidade

Escala:

```text
5 = crítica máxima
4 = alta
3 = média
2 = baixa
1 = informativa
```

Regras de não preenchimento de variáveis estruturais devem ser criticidade 5.

Variáveis especialmente críticas:

```text
sexo;
idade;
relação de parentesco;
condição de residência;
identificadores técnicos.
```

---

## 34. Ação recomendada

Valores padronizados:

```text
Corrigir
Verificar no terreno
Verificar no terreno com prioridade
Revisar em gabinete
Corrigir em gabinete / suporte técnico
Monitorar
```

Orientação:

```text
falha de completude obrigatória -> Corrigir;
valor inválido -> Corrigir;
caso suspeito/plausibilidade -> Verificar no terreno;
erro de chave/integridade -> Corrigir em gabinete / suporte técnico;
preenchimento fora do universo -> Revisar em gabinete.
```

---

## 35. Regras transversais e uso de EXISTS

Algumas regras dependem de tabelas relacionadas.

Exemplo:

```sql
STATUS = 1
AND TRIM(CAST(AFF001 AS CHAR)) = '2'
AND EXISTS (
  SELECT 1
  FROM agregado_emigracao ae
  WHERE ae.AFA000 = agregado.ID
)
```

Interpretação:

```text
O agregado declarou que não possui emigrante, mas existe registro detalhado na tabela agregado_emigracao.
```

Essas regras são mais adequadas para execução direta em SQL/MySQL do que para conversão para R/data.table.

---

## 36. Aplicação futura das regras

A aplicação das regras deve preferencialmente gerar uma tabela longa de falhas:

```text
ID_REGISTRO
TABELA
ID_REGRA
MENSAGEM_FALHA
ACAO_RECOMENDADA
CRITICIDADE
```

Cada regra vira um `SELECT`.

Exemplo:

```sql
SELECT
  ID AS ID_REGISTRO,
  'IND00001' AS ID_REGRA,
  'IN-03 (Sexo) não preenchido.' AS MENSAGEM_FALHA,
  'Corrigir' AS ACAO_RECOMENDADA,
  5 AS CRITICIDADE
FROM individuo
WHERE STATUS = 1
  AND INACOL = 0
  AND (
    IND0030 IS NULL
    OR TRIM(CAST(IND0030 AS CHAR)) = ''
  )
```

Regras múltiplas devem ser unidas por:

```sql
UNION ALL
```

---

## 37. Recomendações para Codex

Ao implementar ou revisar os scripts de extração dos XMLs, o Codex deve garantir:

```text
1. Ler XML estruturalmente, não apenas como texto.
2. Preservar qitem id.
3. Identificar variável, question e descrição.
4. Extrair regras de entrada.
5. Extrair saltos e bypass.
6. Separar universo de salto.
7. Produzir dependência de preenchimento.
8. Produzir regra de falha por missing.
9. Produzir regra de preenchimento fora do universo.
10. Tratar TRUE corretamente.
11. Preservar VISITA quando substantiva.
12. Separar IND e INU.
13. Aplicar INACOL = 0 para IND.
14. Aplicar INACOL = 1 para INU.
15. Aplicar STATUS = 1 como filtro geral inicial.
16. Usar question exatamente como no dicionário.
17. Tratar identificadores como texto.
18. Gerar saídas auditáveis.
19. Não corrigir automaticamente os dados.
20. Registrar todas as falhas encontradas.
```

---

## 38. Resumo final da metodologia

A extração das regras dos XMLs deve transformar o fluxo do questionário CAPI em uma matriz de regras operacionais.

Para cada variável:

```text
1. identificar a variável no XML;
2. localizar seu qitem id;
3. localizar suas regras de entrada;
4. localizar saltos/bypass anteriores que afetam a variável;
5. montar a condição de universo;
6. montar a condição de não resposta;
7. montar a condição de não se aplica;
8. montar a condição de preenchimento fora do universo;
9. integrar question e descrição do dicionário;
10. gerar expressão técnica e expressão literal;
11. registrar ação e criticidade.
```

A regra final sempre deve permitir decidir:

```text
a variável deveria estar preenchida?
se sim, está preenchida?
se não deveria estar preenchida, foi preenchida indevidamente?
se está preenchida, o valor é válido?
se combinada com outras variáveis, a combinação é coerente?
```

Esse é o procedimento completo definido para extração e aplicação das regras dos XMLs do RGPH4.
