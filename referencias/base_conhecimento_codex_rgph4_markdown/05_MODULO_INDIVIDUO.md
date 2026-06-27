# 05_MODULO_INDIVIDUO.md – Módulo Indivíduo


> Base de conhecimento RGPH4 para agentes de código.  
> Esta documentação consolida decisões técnicas, metodológicas e operacionais construídas na conversa sobre tratamento, validação, plausibilidade, hierarquia e aplicação de regras do RGPH4.  
> Convenção: manter todos os identificadores como texto; preservar valores originais; registrar falhas sem corrigir automaticamente.


> Este é o documento mais detalhado, pois o módulo indivíduo concentra as regras de residência, listagem, demografia, educação, migração, deficiência/incapacidade, trabalho, fecundidade e indivíduos em coletivos.

## 1. Universo geral

A tabela `individuo` contém indivíduos de alojamentos particulares e coletivos.

```text
INACOL = 0 → indivíduo em alojamento particular, variáveis IND...
INACOL = 1 → indivíduo em alojamento coletivo, variáveis INU...
```

Regras iniciais usam:

```sql
STATUS = 1
```

Para `IND...`:

```sql
STATUS = 1 AND INACOL = 0
```

Para `INU...`:

```sql
STATUS = 1 AND INACOL = 1
```

## 2. Chaves de indivíduo

O `ID` do indivíduo contém os níveis superiores:

```text
1 a 19  = edifício / ID_PONTO
1 a 22  = alojamento
1 a 24  = agregado
25 a 26 = indivíduo
```

Para particulares:

```sql
SUBSTRING(individuo.ID, 1, 24) = agregado.ID
```

Para coletivos:

```sql
SUBSTRING(individuo.ID, 1, 22) = alojamento.ID
```

## 3. Variáveis estruturais principais

Variáveis de maior criticidade:

```text
ID
IND0030 = sexo / IN-03
IND0040 = condição de residência / IN-04
IDADE_INDIVIDUO_EM_ANOS
relação de parentesco, conforme dicionário
```

Não preenchimento dessas variáveis deve ser criticidade 5.

## 4. Regras de residência e visitantes

Variáveis-chave:

```text
IND0040 = condição de residência
IND0050 = condição relacionada a visitante/presença
```

As variáveis:

```text
IND0163
IND0164
IND0165
```

foram tratadas como aplicáveis apenas a visitantes:

```sql
STATUS = 1
AND INACOL = 0
AND TRIM(CAST(IND0040 AS CHAR)) = '2'
AND TRIM(CAST(IND0050 AS CHAR)) = '1'
```

Se esse universo for verdadeiro e a variável estiver vazia, registrar falha de completude condicional.

## 5. População residente

Para indicadores e regras de completude de residentes, foi definido usar:

```sql
IND0040 = 1
```

especialmente em scripts do dashboard e análise de qualidade.

## 6. Educação

Variáveis de educação mencionadas em listas de frequência e plausibilidade:

```text
IND0060A
IND0101
IND0114
IND0115
IND0141
```

Regras de educação devem respeitar universos de idade e saltos do XML. O dicionário deve fornecer `question`, descrição e valores válidos.

Decisão geral: quando uma variável de educação é condicional, sua completude só deve ser exigida quando o universo de entrada for verdadeiro.

## 7. Migração

Variáveis de migração discutidas aparecem em regras de visitantes e residência, como:

```text
IND0161
IND0162
IND0164
IND0165
IND0167
IND0168
IND0171
IND0181
IND0191
IND0201
IND0211
```

As regras devem identificar:

- campos obrigatórios quando o indivíduo está no universo;
- preenchimento fora do universo;
- coerência com residência/visitante;
- validade de códigos.

## 8. Deficiência/incapacidade

O conteúdo da conversa sobre formação reforçou que incapacidade deve ser baseada em autoavaliação e não em inferência do recenseador. Para validação, regras devem seguir o dicionário e o fluxo do questionário, sem inferir respostas.

## 9. Trabalho e atividade econômica

### 9.1 Variáveis principais

```text
IND0350 = IN-80, trabalhou pelo menos 1 hora mediante remuneração.
IND0361 a IND0368 = sequência de perguntas de cobertura do trabalho.
IND0370 = condição que também pode classificar como ocupado se <= 8.
IND0380 = procura de trabalho.
IND0390 = disponibilidade.
IND0400 = ocupação.
IND0410, IND0470, IND0471, IND0471A, IND0472, IND0473 = variáveis relacionadas a atividade, ocupação, rendimento ou atividade econômica, conforme dicionário.
```

### 9.2 Universo inicial de atividade econômica

A discussão adotou que perguntas iniciais de atividade econômica podem ser aplicadas a pessoas de 5 anos ou mais, para captar também trabalho infantil ou atividades econômicas. A expressão usada em exemplos:

```sql
STATUS = 1
AND INACOL = 0
AND CAST(IDADE_INDIVIDUO_EM_ANOS AS DECIMAL(10,2)) >= 5
```

### 9.3 Completude de IN-80 / IND0350

```sql
STATUS = 1
AND INACOL = 0
AND CAST(IDADE_INDIVIDUO_EM_ANOS AS DECIMAL(10,2)) >= 5
AND (
  IND0350 IS NULL
  OR TRIM(CAST(IND0350 AS CHAR)) = ''
)
```

Mensagem:

```text
IN-80 (Trabalhou pelo menos 1 hora) não preenchida.
```

### 9.4 Sequência IND0361 a IND0368

A lógica é que a próxima pergunta da sequência só é obrigatória se todas as anteriores foram respondidas como `2` / Não.

Exemplo para `IND0364`, cujo `question` correto no dicionário é `IN-81.04`:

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

Exemplo para `IND0368`:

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
AND (
  IND0368 IS NULL
  OR TRIM(CAST(IND0368 AS CHAR)) = ''
)
```

### 9.5 Condição de ocupado/trabalhando

A condição final discutida para considerar a pessoa trabalhando/ocupada é:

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

Essa condição também deve ser usada no cálculo da força de trabalho.

### 9.6 Força de trabalho

Foi corrigida a lógica para que força de trabalho considere corretamente empregados/ocupados e desempregados. A condição de ocupação acima deve entrar no cálculo.

Variáveis de desemprego discutidas:

```text
IND0380 = procurando trabalho
IND0390 = disponível
```

### 9.7 Produção para autoconsumo

Foi discutida a recomendação da ONU Rev. 3 sobre trabalho para próprio consumo. O ponto metodológico adotado: produção para autoconsumo pode ser classificada como trabalho, mas isso não significa automaticamente estar dentro da força de trabalho/emprego de mercado; a distinção deve seguir as recomendações internacionais e a formulação do questionário.

Para scripts, isso significa não inferir emprego apenas por produção para autoconsumo sem mapear a variável específica e o universo recomendado.

## 10. Fecundidade

Universo geral:

```sql
STATUS = 1
AND INACOL = 0
AND TRIM(CAST(IND0030 AS CHAR)) = '2'
AND CAST(IDADE_INDIVIDUO_EM_ANOS AS DECIMAL(10,2)) >= 12
```

Variáveis principais:

```text
IND0480 = teve filho nascido vivo
IND0490 = total de filhos nascidos vivos
IND0511 = filhos homens ainda vivos
IND0512 = filhas mulheres ainda vivas
```

### 10.1 IN-113

`IN-113` foi interpretada como composta por:

```text
IND0511 = Masculino - filhos nascidos vivos que ainda estão vivos
IND0512 = Feminino - filhos nascidos vivos que ainda estão vivos
```

Dependência usada nos exemplos:

```sql
STATUS = 1
AND INACOL = 0
AND IND0030 = 2
AND IDADE_INDIVIDUO_EM_ANOS >= 12
AND IND0480 = 1
```

### 10.2 Consistência

```sql
IND0511 + IND0512 <= IND0490
```

Falha:

```sql
CAST(IND0511 AS DECIMAL(10,2)) + CAST(IND0512 AS DECIMAL(10,2)) > CAST(IND0490 AS DECIMAL(10,2))
```

Mensagem:

```text
IN-113 (Filhos ainda vivos) maior que IN-111 (total de filhos nascidos vivos). Corrigir.
```

### 10.3 Combinação suspeita

Exemplo:

```text
Mulher de 20 a 24 anos com mais de 5 filhos nascidos vivos.
```

Regra:

```sql
STATUS = 1
AND INACOL = 0
AND TRIM(CAST(IND0030 AS CHAR)) = '2'
AND CAST(IDADE_INDIVIDUO_EM_ANOS AS DECIMAL(10,2)) BETWEEN 20 AND 24
AND CAST(IND0490 AS DECIMAL(10,2)) > 5
```

Ação:

```text
Verificar no terreno
```

Criticidade:

```text
3
```

## 11. Mortalidade

Mortalidade é tratada principalmente no módulo `agregado_mortalidade`, mas no módulo indivíduo podem existir vínculos indiretos por composição familiar e consistências demográficas.

## 12. Casos especiais

### 12.1 `STATUS = 4`

Interpretação:

```text
Questionário de indivíduo somente com lista de indivíduos completa.
```

Ainda não tratado no pipeline inicial. Deve ser tratado posteriormente como caso especial de listagem completa e questionário individual em branco.

### 12.2 Morador ausente

Foi considerado erro grave classificar morador ausente como alojamento não ocupado. A orientação operacional é: se o alojamento está ocupado e o morador está ausente, não classificar como vazio; deixar nota informativa e retornar.

### 12.3 Alojamentos coletivos

Usar variáveis `INU`. Relatórios de coletivos devem trazer:

```text
INU000
INU004
INU005
ALA007
ALA006
ALA005
EDXPT
EDYPT
```

## 13. Regras ONU discutidas

Foram discutidas recomendações das Nações Unidas Rev. 3 sobre:

- residência habitual;
- visitantes;
- agricultura/produção para autoconsumo;
- sequência de perguntas para ocupação;
- embaixadas e embaixadores;
- sem abrigo;
- coletivos.

Decisão para scripts: quando a regra internacional alterar o universo, documentar explicitamente e não assumir lógica sem vincular a variável do questionário.

## 14. Frequências de variáveis abertas do indivíduo

Variáveis abertas mencionadas:

```text
IND0060A
IND0101
IND0114
IND0115
IND0141
IND0161
IND0162
IND0164
IND0165
IND0167
IND0168
IND0171
IND0181
IND0191
IND0201
IND0211
IND0230
IND0231
IND0232
IND0233
IND0234
IND0235
IND0236
IND0237
IND0238
IND0257
IND0267
IND0271
IND0371
IND0400
IND0410
IND0470
IND0471
IND0471A
IND0472
IND0473
RE02
INU000
INU004
INU009A
INU010A
INU010B
INU020
INU021
INU022
INU023
INU024
INU025
INU026
INU027
INU027X
INU061
INU062
INU063
INU064
```

## 15. Regra geral de completude de todas as variáveis do indivíduo

Foi solicitado gerar uma regra de completude para cada variável do módulo `individuo` existente no dicionário. A regra deve usar o universo apropriado:

- `IND...`: `STATUS = 1 AND INACOL = 0`
- `INU...`: `STATUS = 1 AND INACOL = 1`
- variáveis derivadas/sistema devem ser avaliadas conforme classificação específica.
