import igraph as ig
import matplotlib.pyplot as plt
import numpy as np
from sklearn.manifold import smacof
from datetime import datetime

graph = open("./mapa-voo-azul-limpo.gml", "r")
g = ig.Graph.Read_GML(graph)


fig, ax = plt.subplots(1, 3, figsize=(18, 6))

fr = datetime.now()
layout_fr = g.layout("fr")  

# Plot 1: Usando Fruchterman-Reingold
ig.plot(
    g,
    target=ax[1],
    layout=layout_fr,
    vertex_size=15,
    vertex_color="lightblue",
    vertex_label=g.vs["label"],
    vertex_label_size=10
)
print(f"Tempo de execução do Fruchterman-Reingold: {datetime.now() - fr}")

# ig.plot(
#     g,
#     target=ax[1],
#     layout=layout_kk,
#     vertex_size=15,
#     vertex_color="lightgreen",
#     vertex_label=g.vs["label"],
#     vertex_label_size=10
# )
# ax[1].set_title("Relaxamento: Kamada-Kawai")

sugi = datetime.now()
layout_sugi = g.layout_sugiyama(hgap=1, vgap=1)

ig.plot(
    g,
    target=ax[0],
    layout=layout_sugi,
    vertex_size=18,
    vertex_color="#ff7f0e",
    edge_width=1.2,
    edge_arrow_size=0.6,
    edge_color="#7f7f7f"
)
ax[0].axis("off")
print(f"Tempo de execução do Sugiyama: {datetime.now() - sugi}")


kk = datetime.now()
layout_kk = g.layout("kk")  

# 3. Geração do Layout por Stress Majorization Puro (SMACOF)
# Calculamos a matriz de distâncias geodésicas (caminhos mais curtos) entre todos os nós
shortest_paths = np.array(g.distances())
# Substituímos infinitos (nós desconectados, se houver) por um valor alto para o algoritmo não quebrar
shortest_paths[np.isinf(shortest_paths)] = shortest_paths[~np.isinf(shortest_paths)].max() * 2

# O SMACOF minimiza o stress global da matriz de distâncias em um plano 2D
coords_stress, _ = smacof(shortest_paths, n_components=2, random_state=42, max_iter=200)
layout_stress = ig.Layout(coords_stress.tolist())

ig.plot(
    g,
    target=ax[2],
    layout=layout_stress,
    vertex_size=15,
    vertex_color="#ff7f0e",
    vertex_label=g.vs["label"] if "label" in g.vs.attributes() else None,
    vertex_label_size=10,
    edge_width=1.2,
    edge_color="#7f7f7f"
)
print(f"Tempo de execução do Kamada-Kawai: {datetime.now() - kk}")

ax[2].axis("off")

#Titulos
ax[0].set_title("Método de Sugiyama\n(Minimização por Camadas)", fontsize=12, fontweight='bold')
ax[1].set_title("Relaxamento: Fruchterman-Reingold")
ax[2].set_title("Stress Majorization\n(Matriz de Distâncias Global)", fontsize=12, fontweight='bold')


plt.tight_layout()
plt.show()