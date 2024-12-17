#include <stdio.h>
#include <stdlib.h>
#include <bits/stdc++.h>
#include <atcoder/all>
using namespace std;
using mint = atcoder::modint998244353;
const int INF = 1<<30;
const long long INFL = 1LL<<60LL;


int main() {
    int n, x;
    cin >> n >> x;
    vector<int> ps(n);
    for (int i = 0; i < n; i++) cin >> ps[i];

    int ans = 0;
    for (int i = 0; i < n; i++){
        if(ps[i] == x) ans = i + 1;
    } 
    cout << ans << endl;
    
    return 0;
}