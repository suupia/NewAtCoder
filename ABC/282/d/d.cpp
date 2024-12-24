#include <iostream>
#include <vector>
#include <queue>
#include <algorithm>
#include <numeric>
#include <utility>

using namespace std;

// 辺からグラフを構築
vector<vector<int>> buildGraph(int n, const vector<pair<int, int>>& edges) {
    vector<vector<int>> graph(n + 1);
    for (const auto& edge : edges) {
        int u = edge.first;
        int v = edge.second;
        graph[u].push_back(v);
        graph[v].push_back(u);
    }
    return graph;
}

// 二項係数 nC2
long long nc2(long long x) {
    return x * (x - 1) / 2;
}

// BFS による二部グラフ判定
bool bfsColor(int start, const vector<vector<int>>& graph, vector<int>& colors, int& red, int& blue) {
    queue<int> q;
    q.push(start);
    colors[start] = 0; // 赤を 0、青を 1 とする
    red = 1;
    blue = 0;

    while (!q.empty()) {
        int current = q.front();
        q.pop();
        for (int neighbor : graph[current]) {
            if (colors[neighbor] == -1) {
                colors[neighbor] = 1 - colors[current];
                if (colors[neighbor] == 0)
                    red++;
                else
                    blue++;
                q.push(neighbor);
            } else if (colors[neighbor] == colors[current]) {
                return false; // 同じ色で隣接している場合、二部グラフではない
            }
        }
    }
    return true;
}

int main() {
    int n, m;
    cin >> n >> m;

    vector<pair<int, int>> edges(m);
    for (int i = 0; i < m; ++i) {
        int u, v;
        cin >> u >> v;
        edges[i] = {u, v};
    }

    auto graph = buildGraph(n, edges);

    vector<int> colors(n + 1, -1); // -1: 未訪問, 0: 赤, 1: 青
    long long totalPairs = nc2(n);
    long long usedPairs = 0;

    for (int i = 1; i <= n; ++i) {
        if (colors[i] == -1) {
            int red = 0, blue = 0;
            if (!bfsColor(i, graph, colors, red, blue)) {
                cout << 0 << endl;
                return 0;
            }
            usedPairs += nc2(red) + nc2(blue);
        }
    }

    long long ans = totalPairs - m - usedPairs;
    cout << ans << endl;

    return 0;
}
