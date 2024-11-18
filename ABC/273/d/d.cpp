#include <stdio.h>
#include <stdlib.h>
#include <bits/stdc++.h>
#include <atcoder/all>
using namespace std;
using mint = atcoder::modint998244353;
const int INF = 1<<30;
const long long INFL = 1LL<<60LL;

pair<int, int> get_direction(char dir){
    if(dir == 'U') return make_pair(-1, 0);
    if(dir == 'D') return make_pair(1, 0);
    if(dir == 'L') return make_pair(0, -1);
    if(dir == 'R') return make_pair(0, 1);
}

int main() {
    // 入力
    int h, w, start_x, start_y;
    cin >> h >> w >> start_x >> start_y;
    --start_x; --start_y;
    int n;
    cin >> n;
    vector grid(h, vector(w, '.'));
    for(int i = 0; i < n; i++) {
        int x, y;
        cin >> x >> y;
        --x; --y;
        grid[x][y] = '#';
    }
    int q;
    cin >> q;
    vector<pair<char, int>> query(q);
    for(int i = 0; i < q; i++) {
        char c;
        int d;
        cin >> c >> d;
        query[i] = make_pair(c, d);
    }

    // デバッグ
    for(int i = 0; i < h; i++) {
        for(int j = 0; j < w; j++) {
            cout << grid[i][j];
        }
        cout << endl;
    }
    

    // 二分探索
    // -> これupper_boundとか使えばいいのでは？
    auto binary_search = [&](int x, int y, pair<int, int> dir) {
        int l = 0, r = INF;
        while(r - l > 1) {
            int m = (l + r) / 2;
            int nx = x + m * dir.first;
            int ny = y + m * dir.second;
            if(nx < 0 || nx >= h || ny < 0 || ny >= w || grid[nx][ny] == '#') r = m;
            else l = m;
        }
        return l;
    };

    // 処理
    int cur_x = start_x, cur_y = start_y;
    for(int i = 0; i < q; i++) {
        // 取得
        char d = query[i].first;
        int l = query[i].second;
        pair<int, int> dir = get_direction(d);
        int dist = binary_search(cur_x, cur_y, dir);
        cout << "dist: " << dist << endl;
        // 出力
        int nx = cur_x + min(l, dist) * dir.first;
        int ny = cur_y + min(l, dist) * dir.second;
        cout << nx + 1 << " " << ny + 1 << endl;
        // 更新
        cur_x = nx;
        cur_y = ny;
    }

    
    return 0;
}