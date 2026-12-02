import Foundation

struct Graph {
    var adj: [String: [String]] = [:]

    mutating func addEdge(from: String, to: String) {
        adj[from, default: []].append(to)
    }

    func countPaths(from start: String, to end: String) -> Int {
        var memo: [String: Int] = [:]

        func visit(_ node: String) -> Int {
            if node == end { return 1 }
            if let cached = memo[node] { return cached }

            let total = adj[node, default: []].reduce(0) { $0 + visit($1) }

            memo[node] = total
            return total
        }

        return visit(start)
    }
}

func buildGraph(path: String) -> Graph {
    var g = Graph()

    let fileURL = URL(fileURLWithPath: path)

    let content = try! String(contentsOf: fileURL, encoding: .utf8)

    for line in content.split(separator: "\n") {
        let nodes = line.split(separator: " ")
        let s = String(nodes[0].dropLast())
        for n in nodes[1...] {
            g.addEdge(from: s, to: String(n))
        }
    }

    return g
}

let g = buildGraph(path: "./input.txt")
let numPaths = g.countPaths(from: "you", to: "out")
print(numPaths)
