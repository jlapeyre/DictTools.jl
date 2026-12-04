# Graphs as dictionaries: build adjacency lists from an edge list, then compute degrees,
# the degree distribution, and connected components.

using DictTools
using Dictionaries: Dictionary
using OrderedCollections: OrderedDict

edges = [(1, 2), (2, 3), (3, 1), (3, 4), (5, 6), (6, 7), (8, 8)]

# Adjacency lists: node => vector of neighbors.
# `update!` pushes onto the vector of an existing node, or inserts a new vector.
function adjacency(T, edges)
    adj = T{Int, Vector{Int}}()
    for (u, v) in edges
        update!(adj, u, ns -> push!(ns, v), [v])
        u == v && continue
        update!(adj, v, ns -> push!(ns, u), [u])
    end
    return adj
end

# Connected components, by breadth-first search. `labels` maps each node to the smallest node in its component.
function components(adj)
    labels = empty(adj, keytype(adj), keytype(adj))
    for start in sort!(collect(keys(adj)))
        haskey(labels, start) && continue
        queue = [start]
        insertnew!(labels, start, start)
        while !isempty(queue)
            u = popfirst!(queue)
            for v in adj[u]
                haskey(labels, v) && continue
                insertnew!(labels, v, start)
                push!(queue, v)
            end
        end
    end
    return labels
end

for T in (Dict, OrderedDict, Dictionary)
    adj = adjacency(T, edges)
    degree = mapvalues(length, adj)
    labels = components(adj)
    println("==== ", T)
    println("adjacency:           ", adj)
    println("degree:              ", degree)
    println("degree distribution: ", count_map(T, values(degree)))
    println("nodes of degree >= 3: ", sort!(collect(keys(filtervalues(>=(3), degree)))))
    # Group nodes by component label. This is "invert" again: another use of `update!` with a vector.
    groups = empty(labels, Int, Vector{Int})
    for (node, label) in pairs(labels)
        update!(groups, label, g -> push!(g, node), [node])
    end
    println("components:          ", sort!(map(sort!, collect(values(groups)))))
    println("component sizes:     ", count_map(T, values(labels)))
end
