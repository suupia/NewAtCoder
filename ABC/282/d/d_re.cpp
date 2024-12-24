#include <stdio.h>
#include <stdlib.h>
#include <bits/stdc++.h>
#include <atcoder/all>
using namespace std;
using mint = atcoder::modint998244353;
const int INF = 1<<30;
const long long INFL = 1LL<<60LL;

// 二項係数 nC2
long long nc2(long long x) {
    return x * (x - 1) / 2;
}

bool bfsColor(int start, const vector<vector<int>>& g, vector<int>& colors, int& black, int& white) {
    queue<int> q;
    q.push(start);
    colors[start] = 0;
    black = 1;
    white = 0;
    while (!q.empty()) {
        int current = q.front();
        q.pop();
        for (int v : g[current]) {
            if (colors[v] == -1) {
                colors[v] = 1 - colors[current];
                if (colors[v] == 0) {
                    black++;
                } else {
                    white++;
                }
                q.push(v);
            } else if (colors[v] == colors[current]) {
                return false; // 同じ色で隣接している場合、二部グラフではない
            }
        }
    }
    return true;
}

int main() {
    int n, m;
    cin >> n >> m;
    vector<vector<int>> g(n); 
    for (int i = 0; i < m; i++) {
        int a, b;
        cin >> a >> b;
        --a; --b;
        g[a].push_back(b);
        g[b].push_back(a);
    }

    vector<int> colors(n, -1); // -1: 未訪問, 0:黒, 1:白
    long long sameColorPairs = 0;

    // 塗られていない頂点ごと（連結成分ごと）に二部グラフの判定を行う
    for (int i = 0; i < n; i++) {
        if (colors[i] != -1) continue;
        int black = 0, white = 0;
        if (!bfsColor(i, g, colors, black, white)) {
            // 二部グラフでない連結成分が1つでもあれば答えは 0
            cout << 0 << endl;
            return 0;
        }
        sameColorPairs += nc2(black) + nc2(white);
    }

    long long ans = nc2(n) - m - sameColorPairs;
    cout << ans << endl;
    
    return 0;
}