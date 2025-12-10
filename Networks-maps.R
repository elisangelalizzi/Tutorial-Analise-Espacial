### Carregamento de bibliotecas
### Descrição das bibliotecas
# assertthat: Pacote para realizar verificações e validações de dados.
# dplyr e purrr: Ferramentas essenciais para manipulação de dados e programação funcional.
# igraph: A principal biblioteca para análise e manipulação de grafos (redes).
# ggplot2, ggraph e ggmap: Bibliotecas poderosas para visualização de dados, redes e mapas.
# maps: Pacote para obter os dados de polígonos do mapa-múndi.

library(assertthat)
library(dplyr)
library(purrr)
library(igraph)
library(ggplot2)
library(ggraph)
library(ggmap)
library(maps) # <-- PACOTE ADICIONADO

#################################################################################
### Leitura do banco de dados
# Carrega os dados dos nós (vértices) a partir de um arquivo de texto.
nodes <- read.table("nodes.txt", header=T)

# Renomeia as colunas para um padrão consistente em minúsculas.
colnames(nodes) <- c('id', 'lon', 'lat', 'name')

attach(nodes) # 'attach' não é recomendado, mas mantido.
# head(nodes) 

##########################################################################################
### Configuração de parâmetros aleatórios
# O arquivo 'nodes.txt' contém os "países" (nós) do gráfico.
# Agora, vamos criar conexões aleatórias (arestas/edges) entre eles.

set.seed(123) # Define a semente aleatória para reprodutibilidade.

N_EDGES_PER_NODE_MIN <- 1
N_EDGES_PER_NODE_MAX <- 4
N_CATEGORIES <- 4

###############################################################################################
### Geração das arestas (edges)
# Itera sobre cada 'id' de nó para criar conexões aleatórias.

edges <- map_dfr(nodes$id, function(id) {
  # 1. Define um número aleatório 'n' de conexões
  n <- floor(runif(1, N_EDGES_PER_NODE_MIN, N_EDGES_PER_NODE_MAX + 1))
  
  # 2. Sorteia 'n' IDs de destino
  to <- sample(1:max(nodes$id), n, replace = FALSE)
  
  # 3. Remove "auto-loops" (conexões do nó com ele mesmo)
  to <- to[to != id]
  
  # 4. Sorteia categorias e pesos
  categories <- sample(1:N_CATEGORIES, length(to), replace = TRUE)
  weights <- runif(length(to))
  
  # 5. Retorna um data.frame (usando tibble, que é o moderno)
  # (map_dfr irá juntar todos os data.frames no final)
  tibble(from = id, to = to, weight = weights, category = categories) # <-- FUNÇÃO ATUALIZADA
})

# Converte 'category' para fator (ideal para legendas no ggplot2)
edges <- edges %>% mutate(category = as.factor(category))

###############################################################################################
### Criação do objeto grafo (igraph)
# Constrói um grafo não-direcionado com os nós e arestas.
g <- graph_from_data_frame(edges, directed = FALSE, vertices = nodes)
plot(g) # teoria dos grafos

###############################################################################################
### Preparação de dados para o plot (ggplot2)
# Adiciona coordenadas (x, y, xend, yend) à tabela de arestas para o ggplot2.

edges_for_plot <- edges %>%
  # Junta as coordenadas (lon, lat) do nó de ORIGEM (from)
  inner_join(nodes %>% select(id, lon, lat), by = c('from' = 'id')) %>%
  rename(x = lon, y = lat) %>%
  
  # Junta as coordenadas (lon, lat) do nó de DESTINO (to)
  inner_join(nodes %>% select(id, lon, lat), by = c('to' = 'id')) %>%
  rename(xend = lon, yend = lat)

# Verificação de segurança: garante que nenhuma aresta foi perdida.
assert_that(nrow(edges_for_plot) == nrow(edges))

###############################################################################################
### Adição de pesos aos nós (vértices)
# Calcula o "grau" (número de conexões) de cada nó.
nodes$weight = degree(g)

###############################################################################################
### Preparação do Mapa-Mundi (NOVA ETAPA)
# Carrega os dados de polígonos do mapa-múndi do pacote 'maps'
world_map <- map_data("world")

###############################################################################################
### Visualização: Criação do mapa com ggplot2

mapa_plot <- ggplot() +
  
  # 1. Desenha o mapa-múndi como a camada de fundo (NOVA CAMADA)
  # 'group = group' é essencial para o geom_polygon conectar os pontos corretamente.
  geom_polygon(data = world_map, aes(x = long, y = lat, group = group), 
               fill = "#f0f0f0", color = "gray60", linewidth = 0.2) +
  
  # 2. Desenha as conexões (arestas) sobre o mapa
  geom_segment(data = edges_for_plot, 
               aes(x = x, y = y, xend = xend, yend = yend, color = category),
               alpha = 0.5) +
  
  # 3. Desenha os países (nós) sobre o mapa
  geom_point(data = nodes, 
             aes(x = lon, y = lat, size = weight), 
             color = "black", fill = "skyblue", shape = 21, alpha = 0.8) +
  
  # 4. Adiciona os rótulos de texto (nomes dos países)
  geom_text(data = nodes, aes(x = lon, y = lat, label = name), 
            vjust = -1.5, size = 3, check_overlap = TRUE) +
  
  # 5. Corrige a projeção do mapa (IMPORTANTE)
  # Isso garante que a proporção lon/lat esteja correta, evitando distorções.
  coord_quickmap() +
  
  # 6. Usa tema limpo (sem eixos ou grades)
  theme_void() +
  
  # 7. Define os títulos e legendas
  labs(title = "Mapa de Conexoes Aleatorias",
       subtitle = "O tamanho do no representa seu numero de conexoes (grau)",
       size = "Num. de Conexoes",
       color = "Categoria")

# Exibe o mapa na aba 'Plots'
# Esta é a única saída que será mostrada no documento final.
print(mapa_plot)



