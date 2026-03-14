import Data.Graph

grafo = buildG(1,4) [(1,2),(2,3),(3,1),(4,1)]

main = do
        print grafo -- imrime grafo
        print $ vertices grafo -- imprime todos os vertices do grafo
        print $ edges grafo -- imprime todas as arestas do grafo
        print $ outdegree grafo -- imprime o grau de saida de todos os vertices do grafo
        print $ indegree grafo -- imprime o grau de entrada de todos os vertices do grafo
        print $ reachable grafo 1 -- lista de vertices alcancaves de um dado vertice
        print $ reachable grafo 4 -- lista de vertices alcancaves de um dado vertice
        print $ path grafo 1 4 -- o segun vertice é alcançavel a partir do primeiro
        print $ path grafo 4 1