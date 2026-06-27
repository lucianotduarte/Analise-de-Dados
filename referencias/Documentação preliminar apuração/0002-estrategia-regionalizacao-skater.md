# RDM 0002: Estratégia de Regionalização Espacialmente Restrita via Algoritmo SKATER para Imputação Probabilística

**Status:** Aprovado  
**Data:** 27/06/2026  
**Autor:** Equipe Técnica de Tratamento de Dados - RGPH-4  
**Projeto:** Quarto Recenseamento Geral da População e Habitação da Guiné-Bissau  

---

## 1. Contexto Metodológico
Na fase de imputação probabilística (Subprocesso 5.4 do GSBPM) para o tratamento das omissões e inconsistências residuais do RGPH-4, a escolha de um "Doador" para um "Receptor" não pode ocorrer de forma global ou puramente aleatória. Em censos demográficos, impera o princípio do efeito de vizinhança: características socioeconômicas mudam drasticamente de acordo com a geografia (ex: perfis urbanos de Bissau vs. perfis rurais das regiões do interior).

Se o algoritmo de Hot-Deck ignorar a geografia, corre-se o risco de aproximar realidades socioeconômicas incompatíveis. Se ignorar a similaridade estatística, a variância dos dados imputados será artificialmente inflacionada. Adicionalmente, rodar uma matriz de distância combinatória global sobre 2,5 milhões de registros estouraria a capacidade de memória RAM do servidor de 64 GB.

Esta decisão formaliza a implementação da **Regionalização Espacialmente Restrita (Spatially Constrained Clustering)** para dividir o território da Guiné-Bissau em lotes de processamento estatisticamente ótimos.

---

## 2. Fundamentação Científica e Ferramental

O método adotado baseia-se na Teoria dos Grafos aplicada à estatística espacial, tendo como referências obrigatórias:

* **Referência Fundacional:** ASSUNÇÃO, R. M., NEVES, M. C., CÂMARA, G., & DA COSTA, C. (2006). *Efficient regionalization techniques for socio-economic geographical units using minimum spanning trees.* **International Journal of Geographical Information Science**, 20(7), 797-811.
* **Validação no Ambiente R:** BIVAND, R. S., PEBESMA, E., & GÓMEZ-RUBIO, V. (2013). *Applied Spatial Data Analysis with R*. Springer. (Abordagem prática de clusterização restrita).

### Implementação Computacional
O fluxo será programado em R utilizando o pacote **`spdep`** através da função nativa **`skater()`**. O algoritmo cria uma **Árvore Geradora Mínima (Minimum Spanning Tree - MST)** ligando os setores censitários adjacentes e, em seguida, realiza podas cirúrgicas nas arestas desse grafo para isolar os lotes finais.

---

## 3. Mecanismo Técnico do Algoritmo em 3 Passos

O script `02_regionalizacao_skater.R` executará a regionalização no nível de **Setor Censitário** antes de carregar os microdados dos indivíduos, seguindo os passos abaixo:

### Passo 1: Extração e Agregação de Atributos de Similaridade
Como os indivíduos contêm os dados faltantes que motivam o processo, a similaridade não é calculada indivíduo por indivíduo, mas sim pelos agregados estruturais do Setor Censitário extraídos da base bruta válida. O R computará para cada setor:
1.  Proporção de domicílios com acesso a poços protegidos / água canalizada.
2.  Proporção de domicílios com paredes de blocos de cimento/adobe estável.
3.  Taxa bruta de alfabetização daquela área geográfica.

### Passo 2: Construção da Matriz de Contiguidade Espacial
Utilizando o Shapefile oficial de setores censitários da Guiné-Bissau, o R gerará uma matriz de vizinhança baseada no critério **Queen** (ou **Rook**) através das funções `poly2nb()` e `nb2listw()`. Isso garante que o algoritmo saiba matematicamente quais setores tocam as fronteiras uns dos outros física e geometricamente.

### Passo 3: Poda da Árvore e Criação dos Lotes
O algoritmo `skater()` cruzará a matriz de contiguidade espacial (Passo 2) com a matriz de distância euclidiana dos atributos socioeconômicos (Passo 1). Ele conectará os setores vizinhos mais parecidos e cortará os elos mais dissimilares, garantindo que:
* Todos os setores censitários dentro de um lote sejam vizinhos físicos contíguos no mapa.
* A variância socioeconômica interna do lote seja minimizada ao máximo.

---

## 4. Restrições Estatísticas de Escala (Critérios de Parada)

Para garantir a qualidade estatística e a estabilidade da infraestrutura de hardware (64 GB de RAM), o algoritmo SKATER será configurado com restrições rígidas de piso e teto como critérios de parada para a formação dos clusters:

* **O PISO (Mínimo de Registros para o Pool de Doadores):** Cada lote regionalizado precisa ter massa crítica suficiente de questionários sem erros para atuar como potenciais doadores no Hot-Deck. Ficou definido que um lote **nunca poderá conter menos de 10.000 a 20.000 indivíduos**. Lotes menores geram o fenômeno de "exaustão de doadores", onde o mesmo registro limpo é copiado repetidamente, destruindo a distribuição estatística.
* **O TETO (Limite de Otimização In-Memory do Servidor):** Para garantir que as operações vetorizadas de cálculo de distância do `data.table` permaneçam instantâneas e sem paginação em disco, cada lote **nunca poderá ultrapassar 150.000 indivíduos**. Áreas metropolitanas densas e altamente homogêneas que estourarem esse limite serão forçadas a sofrer subdivisões adicionais usando barreiras administrativas ou distritos de recenseamento (DR).

---

## 5. Fluxo de Trabalho e Integração com Banco de Dados (MySQL)

A regionalização atuará como um indexador pré-processado na pipeline, eliminando a sobrecarga de processamento geográfico em tempo real:

1.  O script R lê as geometrias e os agregados iniciais do MySQL.
2.  O SKATER processa o zoneamento estatístico e gera uma tabela de indexação simples: `[Cod_Setor_Censitario, ID_Lote_Probabilistico]`.
3.  Essa tabela indexada é gravada de volta no banco de dados em `rgph4_tratado.tb_index_lotes`.
4.  Na Macroetapa VI (Imputação Probabilística), o loop de execução no servidor simplesmente filtra a base principal em lotes usando essa chave indexada:
    ```r
    # Processamento fatiado linear e ultra-eficiente em memória RAM
    for (i in unique(tb_index_lotes$ID_Lote_Probabilistico)) {
        lote_atual <- base_individuos[ID_Lote_Probabilistico == i]
        # Executa algoritmo de Hot-Deck de vizinho mais próximo localmente
        ...
    }
    ```

---

## 6. Pontos de Atenção e Riscos Metodológicos
* **Setores Órfãos ou Ilhas:** Setores censitários correspondentes a ilhas isoladas (ex: Arquipélago de Bijagós) que não possuem contiguidade física terrestre precisam de tratamento de exceção no script, forçando a conexão do grafo via proximidade euclidiana marítima com o porto continental mais próximo para evitar erros de nós isolados.
* **Sensibilidade às Variáveis Escolhidas:** Se as variáveis do Passo 1 forem mal correlacionadas com a pobreza ou hábitos demográficos, os lotes perderão eficiência preditiva. A validação das variáveis de clusterização deve ser homologada pela equipe de demografia antes da rodada oficial.