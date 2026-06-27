# Geração da Planilha `regras final.xlsx` – Procedimento Completo

## 1. Objetivo

Este documento registra o procedimento utilizado para gerar a planilha `regras final.xlsx`, consolidando as regras de validação, preenchimento, salto, universo, consistência, plausibilidade e integridade estrutural do RGPH4.

Ele complementa o documento `REGRAS_EXTRAIDAS_XML_DETALHADO.md`.

Enquanto o documento dos XMLs explica como interpretar fluxos e universos a partir dos questionários CAPI, este documento explica o processo completo que levou à planilha final de regras, incluindo:

- extração de regras dos scripts existentes;
- uso do dicionário original;
- incorporação das regras extraídas dos XMLs;
- padronização das colunas da planilha;
- criação dos identificadores de regras;
- criação das expressões lógicas;
- criação das mensagens para campo/supervisão;
- definição de ações recomendadas;
- definição de criticidade;
- revisão das expressões incompletas;
- consolidação das versões intermediárias.

---

## 2. Natureza da planilha `regras final.xlsx`

A planilha `regras final.xlsx` é o catálogo operacional consolidado de regras do RGPH4.

Ela não é apenas uma cópia dos scripts antigos. Ela resulta de um processo de:

```text
extração
interpretação
normalização
padronização
classificação
revisão
consolidação
```

Cada linha representa uma regra aplicável a uma tabela, variável ou relação entre tabelas.

O objetivo da planilha é alimentar scripts capazes de:

```text
aplicar regras nas bases brutas
preservar todos os valores originais
registrar todas as falhas encontradas
gerar bases marcadas
gerar tabela longa de falhas
não corrigir automaticamente os dados
```

---

## 3. Fontes utilizadas

### 3.1 Scripts existentes

Foram consideradas regras existentes nos scripts de validação, plausibilidade, consistência e relatórios.

Exemplos de scripts considerados:

```text
10_validar_edificio.R
11_validar_alojamento.R
12_validar_agregado.R
13_validar_listagem_no_individuo.R
14_validar_questionario_individuo.R
15_validar_agregado_emigracao.R
16_validar_agregado_mortalidade.R
24b_regras_univariadas_documento.R
25_detectar_combinacoes_estranhas.R
25b_detectar_combinacoes_estranhas_parte2.R
Consolidação de regras de validade e consistencia.R
```

Desses scripts foram extraídas regras de:

```text
completude
completude condicional
valor inválido
preenchimento fora do universo
consistência entre variáveis
plausibilidade
combinações suspeitas
integridade hierárquica
alertas operacionais
regras transversais
```

### 3.2 Dicionário original

O dicionário original foi a fonte oficial para:

```text
módulo
tabela
variável técnica
question
descrição
tipo
tamanho
categorias
códigos válidos
rótulos
campos abertos associados
```

A coluna `question` foi considerada obrigatória porque é a referência usada no aplicativo de coleta e no manual do Agente Recenseador.

Exemplos:

```text
IND0030 -> question = IN-03 -> Sexo
IND0364 -> question = IN-81.04
```

### 3.3 XMLs dos questionários

Os XMLs foram usados para interpretar:

```text
universos
saltos
bypass
qitem id
dependências de preenchimento
variáveis precedentes
não resposta
não se aplica
preenchimento fora do universo
```

O detalhamento completo está em:

```text
REGRAS_EXTRAIDAS_XML_DETALHADO.md
```

### 3.4 Decisões metodológicas da conversa

Foram incorporadas decisões metodológicas como:

```text
aplicar regras inicialmente apenas para STATUS = 1
separar indivíduos particulares e coletivos por INACOL
usar IND para INACOL = 0
usar INU para INACOL = 1
usar question nas mensagens
criar uma regra de completude para cada variável do módulo indivíduo
padronizar ações recomendadas
padronizar criticidade
interpretar comentários /* ... */ em expressões operacionais
não corrigir dados automaticamente
```

---

## 4. Etapas do processo

O processo de geração da planilha seguiu esta sequência:

```text
1. Levantar regras existentes nos scripts.
2. Identificar módulo e tabela de cada regra.
3. Relacionar cada regra ao dicionário original.
4. Incorporar regras de universo e salto extraídas dos XMLs.
5. Criar modelo padronizado da planilha.
6. Validar as colunas do modelo.
7. Definir o padrão de ID_REGRA.
8. Definir STATUS = 1 como universo geral inicial.
9. Separar regras IND e INU por INACOL.
10. Criar dependência de preenchimento/verificação.
11. Criar variáveis precedentes.
12. Criar expressão lógica da falha/caso suspeito.
13. Criar expressão lógica literal.
14. Criar mensagem para campo/supervisão.
15. Definir ação recomendada.
16. Definir criticidade.
17. Revisar expressões com comentários ou marcadores.
18. Gerar regras de completude para todas as variáveis do módulo indivíduo.
19. Consolidar regras de todos os tipos.
20. Produzir a versão `regras final.xlsx`.
```

---

## 5. Estrutura final da planilha

A estrutura validada da planilha contém as seguintes colunas:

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

---

## 6. Padrão do `ID_REGRA`

Foi adotado o padrão:

```text
AAA99999
```

Onde:

```text
AAA = prefixo do módulo
99999 = número sequencial com cinco dígitos
```

Prefixos definidos:

```text
EDI = Edifício
ALO = Alojamento
AGR = Agregado
IND = Indivíduo em alojamento particular
INU = Indivíduo em alojamento coletivo
EMI = Emigração
MOR = Mortalidade
UTI = Utilização / paradata
EST = Estrutura / cartografia
TRV = Regras transversais entre tabelas
```

Exemplos:

```text
EDI00001
ALO00001
AGR00001
IND00001
INU00001
TRV00001
```

Justificativa:

```text
facilita ordenação
facilita filtragem por módulo
evita IDs longos
permite expansão futura
separa claramente IND e INU
```

---

## 7. Universo geral das regras

Foi definido que, na primeira etapa, as regras serão aplicadas apenas aos registros com:

```sql
STATUS = 1
```

Interpretação:

```text
questionário completo/finalizado
```

Demais status ficam para tratamento posterior:

```text
0 = não iniciado
2 = incompleto
3 = incompleto
4 = questionário de indivíduo apenas com lista de indivíduos completa
```

---

## 8. Separação entre IND e INU

A tabela `individuo` contém dois universos:

```text
INACOL = 0 -> indivíduo em alojamento particular
INACOL = 1 -> indivíduo em alojamento coletivo
```

Regras de variáveis com prefixo `IND`:

```sql
STATUS = 1
AND INACOL = 0
```

Regras de variáveis com prefixo `INU`:

```sql
STATUS = 1
AND INACOL = 1
```

Essa decisão foi incorporada na planilha e deve ser preservada em qualquer regeneração futura.

---

## 9. Uso da coluna `question`

A coluna `question` deve vir exatamente do dicionário.

Exemplos:

```text
IND0030 -> IN-03
IND0364 -> IN-81.04
```

A mensagem de campo deve usar `question`, não apenas a variável técnica.

Exemplo correto:

```text
IN-03 (Sexo) não preenchido.
```

Evitar:

```text
IND0030 não preenchido.
```

---

## 10. Tipos de regra

Os tipos de regra incluídos na planilha são:

```text
Estrutural / chave de identificação
Completude obrigatória
Completude obrigatória condicional
Valor inválido
Preenchimento fora do universo
Consistência entre variáveis
Combinação suspeita / plausibilidade
Alerta operacional / verificação de terreno
Integridade relacional entre tabelas
```

---

## 11. Expressão lógica técnica

A coluna principal para aplicação da regra é:

```text
EXPRESSAO_LOGICA_FALHA_CASO_SUSPEITO
```

Ela contém a condição completa que define quando a regra falha ou quando o caso deve ser marcado como suspeito.

### 11.1 Campo vazio

Forma geral:

```sql
VARIAVEL IS NULL
OR TRIM(CAST(VARIAVEL AS TEXT)) = ''
```

Em MySQL:

```sql
VARIAVEL IS NULL
OR TRIM(CAST(VARIAVEL AS CHAR)) = ''
```

### 11.2 Campo preenchido

Forma geral:

```sql
VARIAVEL IS NOT NULL
AND TRIM(CAST(VARIAVEL AS TEXT)) <> ''
```

Em MySQL:

```sql
VARIAVEL IS NOT NULL
AND TRIM(CAST(VARIAVEL AS CHAR)) <> ''
```

---

## 12. Exemplos de expressões

### 12.1 Completude obrigatória

Sexo não preenchido:

```sql
STATUS = 1
AND INACOL = 0
AND (
  IND0030 IS NULL
  OR TRIM(CAST(IND0030 AS TEXT)) = ''
)
```

Mensagem:

```text
IN-03 (Sexo) não preenchido.
```

Ação:

```text
Corrigir
```

Criticidade:

```text
5
```

### 12.2 Completude obrigatória condicional

Variável de visitante `IND0163`:

```sql
STATUS = 1
AND INACOL = 0
AND TRIM(CAST(IND0040 AS TEXT)) = '2'
AND TRIM(CAST(IND0050 AS TEXT)) = '1'
AND (
  IND0163 IS NULL
  OR TRIM(CAST(IND0163 AS TEXT)) = ''
)
```

### 12.3 Preenchimento fora do universo

Forma geral:

```sql
STATUS = 1
AND NOT (CONDICAO_DE_ENTRADA)
AND VARIAVEL IS NOT NULL
AND TRIM(CAST(VARIAVEL AS TEXT)) <> ''
```

### 12.4 Valor inválido

Exemplo com códigos válidos `1` e `2`:

```sql
STATUS = 1
AND INACOL = 0
AND IND0350 IS NOT NULL
AND TRIM(CAST(IND0350 AS TEXT)) <> ''
AND TRIM(CAST(IND0350 AS TEXT)) NOT IN ('1', '2')
```

### 12.5 Consistência entre variáveis

Filhos ainda vivos maior que total de filhos nascidos vivos:

```sql
STATUS = 1
AND INACOL = 0
AND TRIM(CAST(IND0030 AS TEXT)) = '2'
AND CAST(IDADE_INDIVIDUO_EM_ANOS AS REAL) >= 12
AND CAST(IND0511 AS REAL) + CAST(IND0512 AS REAL) > CAST(IND0490 AS REAL)
```

### 12.6 Combinação suspeita

Mulher de 20 a 24 anos com mais de 5 filhos nascidos vivos:

```sql
STATUS = 1
AND INACOL = 0
AND TRIM(CAST(IND0030 AS TEXT)) = '2'
AND CAST(IDADE_INDIVIDUO_EM_ANOS AS REAL) BETWEEN 20 AND 24
AND CAST(IND0490 AS REAL) > 5
```

---

## 13. Expressão lógica literal

Foi criada a coluna:

```text
EXPRESSAO_LOGICA_LITERAL
```

Objetivo:

```text
explicar a regra em linguagem natural
facilitar auditoria metodológica
explicar operadores SQL
permitir validação por equipe não técnica
```

Exemplo:

```text
A regra é aplicada quando o questionário está completo e o indivíduo pertence a alojamento particular. A falha ocorre quando IN-03 (Sexo) está nulo ou vazio. IS NULL significa que o campo está sem valor gravado. TRIM remove espaços antes e depois. CAST converte o valor para texto.
```

---

## 14. Ação recomendada

Valores padronizados:

```text
Corrigir
Verificar no terreno
Verificar no terreno com prioridade
Revisar em gabinete
Corrigir em gabinete / suporte técnico
Monitorar
```

Critérios:

```text
Completude obrigatória -> Corrigir
Valor inválido -> Corrigir
Consistência impossível -> Corrigir
Combinação suspeita -> Verificar no terreno
Preenchimento fora do universo -> Revisar em gabinete
Erro estrutural/chave -> Corrigir em gabinete / suporte técnico
Alerta operacional -> Verificar no terreno
```

---

## 15. Criticidade

Escala:

```text
5 = crítica máxima
4 = alta
3 = média
2 = baixa
1 = informativa
```

Criticidade 5:

```text
ID em branco
sexo em branco
idade em branco
relação de parentesco em branco
condição de residência em branco
inconsistências logicamente impossíveis
```

Criticidade 3:

```text
combinações suspeitas ou plausíveis
casos que exigem verificação, mas podem ser verdadeiros
```

---

## 16. Revisão de comentários `/* ... */`

Em versões intermediárias, algumas expressões ficaram assim:

```sql
STATUS = 1 AND /* regra conforme descrição: EDA003=2 exige preenchimento de EDA003B. */
```

Decisão:

```text
nenhuma regra final deve manter comentários /* ... */
```

O comentário deve ser interpretado.

Exemplo:

```text
EDA003=2 exige preenchimento de EDA003B
```

vira:

```sql
STATUS = 1
AND TRIM(CAST(EDA003 AS TEXT)) = '2'
AND (
  EDA003B IS NULL
  OR TRIM(CAST(EDA003B AS TEXT)) = ''
)
```

A coluna `MENSAGEM_CAMPO_SUPERVISAO` foi usada como apoio na interpretação.

---

## 17. Regras de completude para todas as variáveis do indivíduo

Foi decidido gerar uma regra de completude para cada variável do módulo `individuo` presente no dicionário.

Isso inclui:

```text
variáveis IND...
variáveis INU...
```

Com universos:

```sql
STATUS = 1 AND INACOL = 0
```

para `IND...`, e:

```sql
STATUS = 1 AND INACOL = 1
```

para `INU...`.

---

## 18. Regras transversais

Algumas regras dependem de mais de uma tabela e podem usar `EXISTS`, `NOT EXISTS` ou subconsultas.

Exemplo:

```sql
STATUS = 1
AND TRIM(CAST(AFF001 AS TEXT)) = '2'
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

Essas regras devem ser executadas preferencialmente em SQL/MySQL.

---

## 19. Versões intermediárias

Durante a construção da planilha foram geradas versões intermediárias, incluindo:

```text
catalogo_regras_rgph4_modelo_completo.xlsx
catalogo_regras_rgph4_completo_todas_regras.xlsx
catalogo_regras_rgph4_individuo_completude.xlsx
catalogo_regras_rgph4_individuo_completude_todas_variaveis.xlsx
regras_pra_rever_expressoes_revisadas.xlsx
regras_pra_rever2_expressoes_revisadas.xlsx
regras final.xlsx
```

Função das versões:

```text
modelo completo -> validação da estrutura
catálogo completo -> primeira consolidação ampla
completude indivíduo -> filtro para completude
completude todas variáveis -> regra para cada variável de indivíduo
regras para rever -> revisão de expressões incompletas
regras final -> versão consolidada para aplicação
```

---

## 20. Estratégia de aplicação da planilha

A planilha deve alimentar scripts que gerem:

### 20.1 Tabela longa de falhas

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

As regras são combinadas com:

```sql
UNION ALL
```

### 20.2 Base marcada

Quando necessário, as falhas podem ser agregadas por registro:

```sql
GROUP_CONCAT(ID_REGRA SEPARATOR ' | ') AS REGRAS_FALHADAS
GROUP_CONCAT(MENSAGEM_FALHA SEPARATOR ' | ') AS MENSAGENS_FALHA
GROUP_CONCAT(ACAO_RECOMENDADA SEPARATOR ' | ') AS ACOES_RECOMENDADAS
GROUP_CONCAT(CRITICIDADE SEPARATOR ' | ') AS CRITICIDADES
```

A base marcada deve conter:

```text
todas as variáveis originais
REGRAS_FALHADAS
MENSAGENS_FALHA
ACOES_RECOMENDADAS
CRITICIDADES
```

---

## 21. Resumo final do procedimento

A planilha `regras final.xlsx` foi criada pelo seguinte fluxo:

```text
1. Levantamento das regras nos scripts.
2. Extração de regras dos XMLs.
3. Associação com o dicionário original.
4. Criação de modelo padronizado.
5. Definição de ID_REGRA no padrão AAA99999.
6. Definição de STATUS = 1 como universo geral inicial.
7. Separação de IND/INU por INACOL.
8. Criação de dependência de preenchimento.
9. Criação de variáveis precedentes.
10. Criação da expressão lógica técnica.
11. Criação da expressão lógica literal.
12. Criação da mensagem de campo.
13. Definição de ação recomendada.
14. Definição de criticidade.
15. Geração de regras de completude para todas as variáveis do módulo indivíduo.
16. Inclusão de regras de valor inválido, consistência, plausibilidade e integridade.
17. Revisão de comentários e expressões incompletas.
18. Consolidação final em `regras final.xlsx`.
```

---

## 22. Pontos críticos para manutenção futura

Ao revisar ou regenerar a planilha, preservar:

```text
question oficial nas mensagens
STATUS = 1 como filtro inicial
INACOL = 0 para IND
INACOL = 1 para INU
IDs no padrão AAA99999
ações recomendadas padronizadas
criticidade de 1 a 5
expressões sem comentários pendentes
expressões literais compreensíveis
separação entre universo, salto e preenchimento fora do universo
preservação de todas as variáveis originais
não correção automática dos dados
```
