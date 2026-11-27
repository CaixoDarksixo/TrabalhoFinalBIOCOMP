import json

with open("mapa-voo-azul.json", "r", encoding="utf-8") as f:
    data = json.load(f)

graph = data["graph"]
directed = 1 if graph["directed"] else 0

lines = ["graph [", f"  directed {directed}"]

node_id_map = {}
for i, node in enumerate(graph["nodes"]):
    node_id_map[node["id"]] = i
    lines.append("  node [")
    lines.append(f'    id {i}')
    lines.append(f'    label "{node["id"]}"')
    lines.append(f'    city "{node["city"]}"')
    lines.append(f'    type "{node["type"]}"')
    lines.append("  ]")

for edge in graph["edges"]:
    lines.append("  edge [")
    lines.append(f'    source {node_id_map[edge["source"]]}')
    lines.append(f'    target {node_id_map[edge["target"]]}')
    lines.append("  ]")

lines.append("]")

with open("mapa-voo-azul.gml", "w", encoding="utf-8") as f:
    f.write("\n".join(lines))

print("Arquivo mapa-voo-azul.gml gerado com sucesso!")
