# RDM 0003: Avaliação Técnica e Arquitetural de Motores de Imputação Probabilística: Hot-Deck Customizado (R) vs. CANCEIS

**Status:** Aprovado  
**Data:** 27/06/2026  
**Autor:** Equipe Técnica de Tratamento de Dados - RGPH-4  
**Projeto:** Quarto Recenseamento Geral da População e Habitação da Guiné-Bissau  

---

## 1. Contexto Metodológico
Após a execução das Macroetapas I a V (críticas lógicas e correções determinísticas), a base de dados do RGPH-4 reterá um percentual residual de omissões e inconsistências cruzadas no questionário de indivíduo (módulos de Educação, Emprego, Fecundidade e Migração). Para o preenchimento estatístico dessas lacunas, é mandatório aplicar o **Princípio de Fellegi-Holt**, cujo axioma fundamental determina que a combinação de dados original do informante deve ser modificada o mínimo possível para restabelecer a consistência lógica, preservando a distribuição e a correlação conjunta das variáveis.

A equipe técnica avaliou duas abordagens para operacionalizar esse princípio no servidor de 64 GB de RAM:
1.  **Cenário A:** Algoritmo de Hot-Deck de Vizinho Mais Próximo baseado em distância métrica, programado de forma nativa e vetorizada em **R (`data.table`)**.
2.  **Cenário B:** Implementação do **CANCEIS (Canadian Census Edit and Imputation System)**, software proprietário de linha de comando desenvolvido pela *Statistics Canada*, considerado o padrão-ouro internacional para grandes censos.

Esta decisão registra a análise comparativa entre as duas ferramentas e formaliza a estratégia adotada para o censo de Guiné-Bissau.

---

## 2. Mecanismo Técnico de Funcionamento: Diferenças Estruturais

A tabela abaixo sintetiza as discrepâncias operacionais e teóricas entre as duas soluções avaliadas:

| Critério de Avaliação | Hot-Deck Customizado no R (`data.table`) | CANCEIS (Statistics Canada) |
| :--- | :--- | :--- |
| **Metodologia Base** | **Nearest Neighbor Imputation (NNIM):** Encontra o doador minimizando a distância de atributos dentro de classes rígidas ou lotes. | **Fellegi-Holt Generalizado:** Encontra simultaneamente os campos mínimos a alterar e o doador multidimensional mais próximo. |
| **Resolução de Fluxos** | **Sequencial / Por Blocos:** Corrige as variáveis em uma ordem predefinida. Exige validação sequencial para evitar inconsistências secundárias. | **Simultânea:** Avalia e resolve todas as quebras de regras de salto do indivíduo/família em uma única matriz de otimização. |
| **Rastreabilidade (Logs)** | **Nativa e Instantânea:** O código altera *in-place* na memória e grava a auditoria linha por linha direto no MySQL. | **Indireta:** Exige rotinas complexas de pós-processamento para comparar o arquivo de saída com o de entrada. |
| **Formato de Entrada** | Tabelas indexadas, conexões estruturadas a banco de dados e objetos nativos da linguagem (`data.table`). | Arquivos de texto plano textuais rígidos, de largura fixa (*Flat Files* / posicionado) e dicionários `.mcd`. |
| **Gestão de Doadores** | Exige codificação manual de travas para rotação de registros e prevenção de exaustão de doadores perfeitos. | Possui algoritmos nativos altamente sofisticados de controle, penalização e rotação de doadores. |

---

## 3. Análise de Impacto na Engenharia de Dados do RGPH-4

O fator crítico que guiou esta avaliação não foi a capacidade estatística isolada, mas a **interoperabilidade arquitetural** e a fluidez da pipeline de produção sob o hardware disponível de 64 GB de RAM.

### O Gargalo Operacional do CANCEIS (Cenário B)
Embora o CANCEIS resolva questionários complexos de forma matemática brilhante, sua integração com sistemas modernos de bancos de dados é arcaica. Para utilizá-lo no RGPH-4:
1.  O R teria que ler os dados do MySQL, convertê-los em arquivos texto planos posicionados de largura fixa e exportá-los para o disco do servidor.
2.  O R dispararia o executável do CANCEIS via terminal de comando do sistema operativo (`system()`).
3.  O CANCEIS leria os arquivos, processaria em arquivos temporários próprios e geraria um novo arquivo texto plano com os dados imputados.
4.  O R precisaria ler esse arquivo texto final de volta para a memória e executar uma rotina combinatória pesada de comparação linha por linha com a base anterior para conseguir deduzir o que mudou e conseguir gerar os registros da `tabela_movimentos`.

Esse fluxo de leitura/escrita contínua em disco fragmentaria o processamento por lotes espaciais (SKATER) e anularia os ganhos de velocidade da execução *in-memory* do servidor.

### A Eficiência Vetorizada do R + data.table (Cenário A)
Aproveitando o desenho de lotes espaciais homogêneos estabelecido no **RDM 0002**, o R consegue calcular matrizes de distância métrica (como a Distância de Gower ou Manhattan) de forma extremamente veloz na memória RAM, utilizando paralelização vetorizada. O script interage diretamente com o MySQL, mantendo a integridade da pipeline sem a necessidade de gerar arquivos intermediários textuais no disco.

---

## 4. Decisão Preliminar e Plano de Contingência

Ficou decidido que o projeto adotará uma **Estratégia Híbrida Iterativa**, priorizando a agilidade de desenvolvimento e a integração com o banco de dados, mas mantendo uma salvaguarda metodológica:

### Abordagem Principal: Hot-Deck de Distância Vetorizado no R
A fase probabilística inicial será programada inteiramente dentro do ambiente R, utilizando a infraestrutura estruturada de lotes do SKATER. O script executará o cálculo de proximidade de doadores restringindo a busca estritamente aos clusters geográficos de vizinhança socioeconômica. As substituições serão feitas com o operador `:=` do `data.table` e gravadas em tempo real na `tabela_movimentos` do MySQL.

### Plano de Contingência (Ativação do CANCEIS)
Caso os testes demográficos de colisão de regras e consistência interna revelem que a abordagem sequencial do R está gerando um volume inaceitável de contradições secundárias nos módulos de alta complexidade (como o bloco cruzado de Fecundidade vs. Mortalidade vs. Mercado de Trabalho), **o CANCEIS será ativado exclusivamente para o processamento do arquivo de registros individuais**.

Nesse caso de contingência, a pasta `scripts/02_tratamento_dados/` receberá o script auxiliar `03_contingencia_canceis.R`, encarregado apenas de envelopar a tradução de formatos para o motor estatístico canadense, rodando o bloco crítico de forma isolada.

---

## 5. Pontos de Atenção e Controles de Qualidade
* **Penalização de Distância no R:** Para simular a inteligência do CANCEIS caso fiquemos apenas no R, as funções de distância customizadas devem aplicar "pesos e penalizações". Por exemplo, uma diferença na variável *Alfabetização* deve ter um peso muito maior na busca por um doador de *Emprego* do que uma diferença na variável *Religião*.
* **O Gate de Qualidade como Árbitro:** O *Quality Gate* estabelecido no RDM 0001 (reexecutar a validação lógica estritamente nos registros imputados probabilisticamente) será o indicador definitivo. Se o Hot-Deck no R passar pelo gate com taxa zero de erro residual, a validação do CANCEIS torna-se metodologicamente dispensável.
* **Preservação de ID_IND:** Em caso de ativação da contingência do CANCEIS, o arquivo texto plano gerado deve carregar a chave composta de identificação do indivíduo intacta em suas primeiras colunas, garantindo o perfeito reajuste relacional na reimportação para o MySQL.