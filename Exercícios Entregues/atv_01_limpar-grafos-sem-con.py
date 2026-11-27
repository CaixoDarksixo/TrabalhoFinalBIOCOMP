import igraph as ig

graph = open("./mapa-voo-azul.gml", "r")
g = ig.Graph.Read_GML(graph)

isolados = g.vs.select(_degree=0)
g.delete_vertices(isolados)
g.write_gml("mapa-voo-azul-limpo.gml")
