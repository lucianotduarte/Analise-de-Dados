# 03_MODULO_ALOJAMENTO.md – Módulo Alojamento


> Base de conhecimento RGPH4 para agentes de código.  
> Esta documentação consolida decisões técnicas, metodológicas e operacionais construídas na conversa sobre tratamento, validação, plausibilidade, hierarquia e aplicação de regras do RGPH4.  
> Convenção: manter todos os identificadores como texto; preservar valores originais; registrar falhas sem corrigir automaticamente.


## 1. Universo

O módulo alojamento representa unidades dentro de edifícios/pontos. Cada alojamento está ligado ao edifício por `ID_PONTO`.

Filtro geral inicial:

```sql
STATUS = 1
```

## 2. Variáveis principais discutidas

```text
ID
ID_PONTO
STATUS
COD_DR
ALAQRCODE
ALA001
ALA003
ALA005
ALA006
ALA007
ALB002, ALB003, ALB004, ALB005, ALB008, ALB010, ALB012
ALA007
```

Variáveis específicas usadas em relatórios de coletivos:

```text
ALA005
ALA006
ALA007
```

Variáveis usadas em listagens de revisão:

```text
ALA001
ALA003
ALAQRCODE
```

## 3. Relação com edifício

Join:

```sql
FROM alojamento al
LEFT JOIN edificio e
  ON al.ID_PONTO = e.ID_PONTO
```

Trazer do edifício:

```text
EDXPT
EDYPT
```

## 4. Relação com agregado

Para alojamentos particulares:

```sql
agregado.ID_ALOJAMENTO = alojamento.ID
```

## 5. Alojamentos coletivos

Para `INACOL = 1`, o caminho é:

```text
individuo → alojamento → edificio
```

Não passar por `agregado`.

## 6. Regras de alojamentos vazios

A definição operacional adotada:

```text
Alojamento vazio: ALA003 = 2
```

Foi construída regra de alerta por DR:

1. Calcular percentual de alojamentos vazios por DR.
2. Selecionar DRs com mais de 4% de alojamentos vazios.
3. Dentro desses DRs, reter registros com `ALA003 = 2`.
4. Mensagem:

```text
Verifique se realmente não há ninguém residindo. Se ocupado e morador está ausente, deixe nota informativa.
```

SQL conceitual:

```sql
SELECT ...
FROM alojamento_com_coord a
INNER JOIN drs_vazios_elevados r
  ON a.COD_DR = r.COD_DR
WHERE a.ALA003 IN ('2','02')
```

Foi decidido usar `INNER JOIN` para manter somente DRs presentes em `drs_vazios_elevados`.

## 7. Relatórios HTML para revisão

Para listagens de revisão em terreno, devem ser gerados HTMLs por DR. No layout móvel, usar cartões em vez de tabelas largas.

Colunas finais recomendadas para listagem simplificada:

```text
TIPO_ALERTA
COD_DR
ID_PONTO
ALAQRCODE
QRCODE_CART
EDXPT
EDYPT
LINK_GOOGLE_MAPS_HTML
PROBLEMA_VERIFICAR
```

Posteriormente, para celular, retirar `TIPO_ALERTA` e `COD_DR` da tabela e manter o DR apenas no título.

## 8. Variáveis abertas

Variáveis abertas do alojamento para frequências:

```text
ALB002A
ALB003A
ALB004A
ALB005A
ALB008A
ALB010A
ALB012A
ALA007
```

## 9. Alertas com cartografia

Foi planejado, mas deixado comentado inicialmente, um passo para integrar dados de cartografia:

- alojamentos sem agregado na enumeração;
- com pessoas na cartografia;
- em DRs cuja média de moradores por agregado na enumeração é menor que a da cartografia.

A chave cartográfica deveria ser confirmada com Raphael. Não implementar sem confirmação.
