# Tutorial-Analise-Espacial
## Introdução à Análise Estatística Espacial usando R
Sobre o Minicurso: Este repositório contém o material completo do minicurso “Introdução à Análise Estatística Espacial usando R: da visualização à krigagem”, ministrado por Profa. Dra. Elisangela Ap. S. Lizzi (DAMAT/PPGBIOINFO/UTFPR) durante o VI Fórum de Estatística e Ciência de Dados.

O curso apresenta, de maneira aplicada, um conjunto de técnicas e ferramentas fundamentais da análise espacial, integrando visualização, análise exploratória, modelagem e krigagem.
Todo o conteúdo é reprodutível em R e destinado a estudantes, pesquisadores e profissionais que trabalham com dados georreferenciados.

## Objetivos do Curso

Introduzir conceitos fundamentais de Análise Estatística Espacial.

Demonstrar como construir e comunicar visualizações geográficas de forma adequada.

Ensinar o uso de pacotes essenciais do R para análise espacial: sf, geobr, ggplot2, ggraph, spdep, gstat, entre outros.

Apresentar a teoria básica por trás de processos Gaussianos, funções de covariância, variograma e propriedades como estacionariedade e isotropia.

Realizar aplicações práticas de krigagem espacial usando dados simulados e reais.

### Conteúdo do Repositório

O repositório está organizado de acordo com os módulos do minicurso:

1. Comunicação usando gráficos

Fundamentos de visualização espacial.

Importância do uso estratégico de mapas para comunicar padrões geográficos.

Exemplos de SIG, dashboards epidemiológicos e integração/linkage de bases de dados (SIM, TABnet, IBGE, IPEA).

2. Mapas de Redes (Network Maps)

Arquivo nodes.txt como base para criação de grafos georreferenciados.

Uso de igraph, ggraph, ggmap e maps para visualização de redes sobre mapas globais.

Conexões aleatórias entre nós, pesos e categorias.

Plotagem completa via ggplot2.

3. Mapas do Brasil com o pacote geobr

Inclui exemplos reprodutíveis de:

Leitura de estados, municípios, setores censitários e regiões intermediárias.

Mapas temáticos (coropléticos).

Mapas de processo pontual (bubble maps).

Integração com microdados do Censo via censobr.

4. Introdução Teórica à Geoestatística

Processos Gaussianos espaciais.

Estruturas de covariância e variograma.

Estacionariedade, isotropia, continuidade e diferenciabilidade.

Famílias de funções de covariância: Matérn, exponencial potencializada e casos especiais.

Discussões sobre regularização e influência do suporte da medida.

5. Krigagem Espacial na Prática

Simulação de pontos amostrais no Paraná.

Ajuste de variograma com geoR.

Construção de grade de predição com sf.

Execução da krigagem e visualização do mapa interpolado
