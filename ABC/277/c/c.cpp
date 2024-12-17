#include <stdio.h>
#include <stdlib.h>
#include <bits/stdc++.h>
#include <atcoder/all>
using namespace std;
using mint = atcoder::modint998244353;
using ll = long long;
const int INF = 1<<30;
const long long INFL = 1LL<<60LL;

namespace{
    map<int, vector<int>> g; 
    map<int, int> dist;
}
void dfs(int pos, int parent = -INF, int depth = 0){
    dist[pos] = depth;
    for(int np: g[pos]){
        if(np == parent) continue;
        if(dist[np] != INF) continue;
        dfs(np,pos,depth+1);
    }
}

int main() {
    int n;
    cin >> n;
    set<int> floors; 
    for(int i = 0; i < n; i++){
        int a, b;
        cin >> a >> b;
        --a; --b;
        g[a].push_back(b);
        g[b].push_back(a);
        floors.insert(a);
        floors.insert(b);
        dist[a] = INF;
        dist[b] = INF;
    }
    dfs(0);
    
    int ans = 0;
    for(int floor : floors){
        if(dist[floor] != INF) ans = max(ans, floor);
    }
    cout << ans + 1 << endl; 
    return 0;
}