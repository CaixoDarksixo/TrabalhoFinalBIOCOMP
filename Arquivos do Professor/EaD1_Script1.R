
#' Este script acompanha o "Exercício 1", carregando no RStudio as bibliotecas
#' indicadas na tarefa EaD1.

################################################################################
### Sugestão de repositórios on-line
################################################################################

# Network Repository: https://networkrepository.com/

# Snap: https://snap.stanford.edu/data/index.html

# Kaggle: https://www.kaggle.com/datasets/

################################################################################
### Sugestão de repositórios para análise
################################################################################

################################################################################
### Instalar pacotes
################################################################################
install.packages("RGraphSpace")
install.packages("remotes")
remotes::install_github("schochastics/networkdata")

################################################################################
### Carregar pacotes
################################################################################
library(RGraphSpace)
library(igraph)
library(networkdata)
library(ggplot2)

#-------------------------------------------------------------------------------
# Lista as redes disponíveis no pacote networkdata.
l <- data(package = "networkdata")
net_df <- as.data.frame(l$results)[,c("Item","Title")]

head(net_df)
# Item                                Title
# 1   adjnoun           Words in David Copperfield
# 2  animal_1 Fishstickleback Proximity (weighted)
# 3 animal_10                   Philetairus socius
# 4 animal_11                           Wild birds
# 5 animal_12            Ants Proximity (weighted)
# 6 animal_13         Ants Trophallaxis (weighted)

#-------------------------------------------------------------------------------
# Selecionada redes de interesse, por exemplo:
net_df[ grep("Raiders",net_df$Title), ]
net_df[ grep("Jones",net_df$Title), ]

# movie_367
# movie_368
# movie_369
# movie_406

################################################################################
### Transforma os dados em um objeto igraph
################################################################################
gs <- GraphSpace(movie_367, layout = layout_with_kk(movie_367))
plotGraphSpace(gs, add.label = TRUE)

################################################################################
### Calcula métricas básicas com o igraph
################################################################################

# Número de vértices:
# quantidade de elementos ou entidades representados pelos nós da rede.
vcount(movie_367)

# Número de arestas:
# quantidade de conexões ou relações entre os vértices.
ecount(movie_367)

# Grau de cada vértice:
# número de conexões associadas a cada vértice.
degree(movie_367)

# Grau médio:
# número médio de conexões por vértice na rede.
mean(degree(movie_367))

# Número de componentes conectados:
# quantidade de grupos de vértices que permanecem conectados entre si.
components(movie_367)$no

# Diâmetro da rede:
# Corresponde à maior distância entre dois vértices da rede,
# considerando os caminhos mais curtos.
diameter(movie_367)

# Comprimento médio dos caminhos mais curtos:
# Representa a distância média necessária para conectar dois vértices
# por meio dos caminhos mais curtos.
mean_distance(movie_367)

# Densidade da rede:
# Mede a proporção de conexões existentes em relação ao número máximo
# de conexões possíveis entre os vértices.
edge_density(movie_367)

################################################################################
### Calcula métricas avançadas com o igraph
################################################################################
results <- list()

# Centralidade de proximidade:
# Mede o número de passos necessários para alcançar todos os demais
# vértices da rede a partir de um determinado vértice.
results$closeness <- closeness(movie_367)

# Centralidade de intermediação:
# Mede, aproximadamente, o número de caminhos mais curtos entre pares
# de vértices que passam por um determinado vértice.
results$betweenness <- betweenness(movie_367)

# Centralidade de autovetor:
# Mede a importância de um vértice considerando também a importância
# dos vértices aos quais ele está conectado.
# Atribui maior centralidade aos vértices conectados a outros vértices
# que também possuem alta centralidade.
results$eigen_centrality <- eigen_centrality(movie_367)$vector

# Coeficiente de agrupamento:
# Mede a tendência de os vizinhos de um vértice também estarem conectados
# entre si, indicando a presença de agrupamentos locais na rede.
results$transitivity <- transitivity(movie_367, type = "local", isolates = "zero")

# PageRank:
# Mede a importância de um vértice considerando não apenas o número
# de conexões, mas também a importância dos vértices que apontam para ele.
results$page_rank <-page_rank(movie_367)$vector

################################################################################
### Plotar os resultados
################################################################################
results$degree <- degree(movie_367)
results <- as.data.frame(results)

#-------------------------------------------------------------------------------
ggplot(data = results,
    aes(x = reorder(rownames(results), closeness),
        y = closeness)) +
    geom_col() + coord_flip()



