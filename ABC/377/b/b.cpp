#include <stdio.h>
#include <stdlib.h>
#include <bits/stdc++.h>
#include <atcoder/all>
using namespace std;
using mint = atcoder::modint998244353;
const int INF = 1<<30;
const long long INFL = 1LL<<60LL;

int main() {
    const int n = 8;
    vector grid = vector(n, vector(n, '.'));
    for(int i=0; i<n; i++){
        for(int j=0; j<n; j++){
            cin >> grid[i][j];
        }
    }
    set<int> attackedRows, attackedCols;
    for(int i=0; i<n; i++){
        for(int j=0; j<n; j++){
            if(grid[i][j] == '#'){
                attackedRows.insert(i);
                attackedCols.insert(j);
            }
        }
    }
    int notAttackedRows = n - attackedRows.size();
    int notAttackedCols = n - attackedCols.size();

    int ans = notAttackedRows * notAttackedCols;
    cout << ans << endl;
    
    return 0;
}