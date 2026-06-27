# 02_MODULO_EDIFICIO.md – Módulo Edifício


> Base de conhecimento RGPH4 para agentes de código.  
> Esta documentação consolida decisões técnicas, metodológicas e operacionais construídas na conversa sobre tratamento, validação, plausibilidade, hierarquia e aplicação de regras do RGPH4.  
> Convenção: manter todos os identificadores como texto; preservar valores originais; registrar falhas sem corrigir automaticamente.


## 1. Universo

O módulo edifício representa o nível superior da hierarquia operacional. Cada edifício/ponto pode conter um ou mais alojamentos. O identificador do edifício está alinhado com `ID_PONTO` e `ED_COD_GEO_FIXO`.

Regras gerais do módulo devem ser aplicadas inicialmente para:

```sql
STATUS = 1
```

## 2. Variáveis principais conhecidas

Variáveis discutidas ou utilizadas:

```text
ID
ID_PONTO
ED_COD_GEO_FIXO
EDXPT
EDYPT
COD_DR
STATUS
EDA001, EDA002A, EDA002B, EDA003, EDA003A, EDA003B, EDA004, EDA004A, EDA005
ED_PRECISAO_PT
ED_NUMSAT_PT
```

`EDXPT` e `EDYPT` são coordenadas usadas para gerar links do Google Maps.

## 3. Relações

```text
edificio.id_ponto = alojamento.id_ponto
```

Para coletivos e particulares, a tabela `edificio` é alcançada via `alojamento.id_ponto`.

## 4. Validações estruturais

Exemplos de regras estruturais:

```sql
STATUS = 1 AND (ID IS NULL OR TRIM(CAST(ID AS CHAR)) = '')
STATUS = 1 AND (ID_PONTO IS NULL OR TRIM(CAST(ID_PONTO AS CHAR)) = '')
STATUS = 1 AND (ED_COD_GEO_FIXO IS NULL OR TRIM(CAST(ED_COD_GEO_FIXO AS CHAR)) = '')
```

Criticidade: 5. Ação: corrigir em gabinete/suporte técnico.

## 5. Coordenadas

As coordenadas devem estar disponíveis para listagens de revisão em terreno. Quando importadas como texto, podem exigir conversão:

```r
EDXPT = as.numeric(str_replace(as.character(EDXPT), ',', '.'))
EDYPT = as.numeric(str_replace(as.character(EDYPT), ',', '.'))
```

Link Google Maps:

```text
https://www.google.com/maps/search/?api=1&query=LATITUDE,LONGITUDE
```

Usar `EDYPT` como latitude e `EDXPT` como longitude.

## 6. Plausibilidade espacial

Foram discutidas análises espaciais e mapas de calor para diferença de população e concentração. A decisão metodológica relevante é que a concentração espacial deve poder ser avaliada independentemente do volume populacional absoluto em áreas muito densas.

## 7. Regras de preenchimento abertas

Variáveis abertas do edifício a serem avaliadas em tabelas de frequência:

```text
EDA002A
EDA002B
EDA003A
EDA003B
EDA004A
```

Essas frequências devem ser gravadas em relatórios próprios de variáveis abertas.

## 8. Regra exemplo EDI00013

Foi identificada uma regra com comentário na expressão:

```sql
STATUS = 1 AND /* regra conforme descrição: EDA003=2 exige preenchimento de EDA003B. */
```

A interpretação correta é:

```sql
STATUS = 1
AND TRIM(CAST(EDA003 AS CHAR)) = '2'
AND (EDA003B IS NULL OR TRIM(CAST(EDA003B AS CHAR)) = '')
```

Mensagem: variável complementar/especificação não preenchida quando exigida.

Impacto: comentários `/* ... */` nas expressões devem ser interpretados e transformados em lógica operacional.
