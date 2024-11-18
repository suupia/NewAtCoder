#include <stdio.h>
#include <stdlib.h>
#include <bits/stdc++.h>
#include <atcoder/all>
using namespace std;
using mint = atcoder::modint998244353;
const int INF = 1<<30;
const long long INFL = 1LL<<60LL;

int main() {
    // 入力
    int h, w, start_row, start_col, n;
    cin >> h >> w >> start_row >> start_col >> n;
    map<int, vector<int>> row_map, col_map;
    for (int i = 0; i < n; i++) {
        int x, y;
        cin >> x >> y;
        row_map[x].push_back(y);
        col_map[y].push_back(x);
    }

    // それぞれのmapをソート
    for (auto& [key, value] : row_map) {
        ranges::sort(value);
    }
    for (auto& [key, value] : col_map) {
        ranges::sort(value);
    }

    // クエリ
    int q;
    cin >> q;
    vector<pair<char, int>> query(q);
    for (int i = 0; i < q; i++) {
        char c;
        int d;
        cin >> c >> d;
        query[i] = make_pair(c, d);
    }

    // 処理
    int cur_row = start_row, cur_col = start_col; // 1-indexed
    for (int i = 0; i < q; i++) {
        auto [c, l] = query[i];
        if (c == 'U') {
            auto it = col_map.find(cur_col); // 現在の列にある壁（障害物）の位置を取得
            int lb = 0;  // 下限は1-indexedでの最小値より1小さい値
            if (it != col_map.end()) { // 現在の列に壁が存在する場合
                vector<int>& vec = it->second;
                auto it2 = lower_bound(vec.begin(), vec.end(), cur_row); // 現在の行より上（小さい側）の壁を探索
                if (it2 != vec.begin()) it2--, lb = *it2; // 一つ前の壁の位置が下限となる
            }
            cur_row = max(cur_row - l, lb + 1); // 移動先の行を計算（下限を超えない範囲に制限）
        } else if (c == 'D') {
            auto it = col_map.find(cur_col); // 現在の列にある壁（障害物）の位置を取得
            int ub = h + 1;  // 上限は1-indexedでの最大値より1大きい値
            if (it != col_map.end()) { // 現在の列に壁が存在する場合
                vector<int>& vec = it->second;
                auto it2 = lower_bound(vec.begin(), vec.end(), cur_row); // 現在の行より下（大きい側）の壁を探索
                if (it2 != vec.end()) ub = *it2; // 壁の位置が上限となる
            }
            cur_row = min(cur_row + l, ub - 1); // 移動先の行を計算（上限を超えない範囲に制限）
        } else if (c == 'L') {
            auto it = row_map.find(cur_row); // 現在の行にある壁（障害物）の位置を取得
            int lb = 0;  // 下限は1-indexedでの最小値より1小さい値
            if (it != row_map.end()) { // 現在の行に壁が存在する場合
                vector<int>& vec = it->second;
                auto it2 = lower_bound(vec.begin(), vec.end(), cur_col); // 現在の列より左（小さい側）の壁を探索
                if (it2 != vec.begin()) it2--, lb = *it2; // 一つ前の壁の位置が下限となる
            }
            cur_col = max(cur_col - l, lb + 1); // 移動先の列を計算（下限を超えない範囲に制限）
        } else if (c == 'R') {
            auto it = row_map.find(cur_row); // 現在の行にある壁（障害物）の位置を取得
            int ub = w + 1;  // 上限は1-indexedでの最大値より1大きい値
            if (it != row_map.end()) { // 現在の行に壁が存在する場合
                vector<int>& vec = it->second;
                auto it2 = lower_bound(vec.begin(), vec.end(), cur_col); // 現在の列より右（大きい側）の壁を探索
                if (it2 != vec.end()) ub = *it2; // 壁の位置が上限となる
            }
            cur_col = min(cur_col + l, ub - 1); // 移動先の列を計算（上限を超えない範囲に制限）
        }
        cout << cur_row << " " << cur_col << endl; // 現在の位置を出力
    }
    
    return 0;
}
