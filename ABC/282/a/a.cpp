#include <stdio.h>
#include <stdlib.h>
#include <bits/stdc++.h>
#include <atcoder/all>
using namespace std;
using mint = atcoder::modint998244353;
const int INF = 1<<30;
const long long INFL = 1LL<<60LL;

int main() {
    int k;
    cin >> k;

    string ans;
    for(int i = 0; i < k; i++){
        ans += ('A'+i); 
    }
    cout << ans << endl;
    
    return 0;
}