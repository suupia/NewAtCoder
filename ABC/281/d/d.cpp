#include <stdio.h>
#include <stdlib.h>
#include <bits/stdc++.h>
#include <atcoder/all>
using namespace std;
using mint = atcoder::modint998244353;
const int INF = 1<<30;
const long long INFL = 1LL<<60LL;
typedef long long ll;

int main() {
    int n, m, d;
    cin >> n >> m >> d;
    vector<ll> as(n);
    for(int i = 0; i < n; i++) cin >> as[i];
    // i番目までの数を使ってj個の数を選んでmodの合計がkになるような最大値
    vector dp = vector(n+1, vector(m+1, vector(d+1, -1LL)));

    dp[0][0][0] = 0; 
    for (int i = 0; i < n; i++) {
        for (int j = 0; j <= m; j++) {
            for (int k = 0; k <= d; k++) {
                if(dp[i][j][k] == -1LL) continue; // [i][j][k]に到達できない場合はそこから配ることができない
                auto ni = i+1;
                // i番目の数を選ぶ
                if (j < m) {
	                auto nk = (k+as[i])%d; 
                    dp[ni][j+1][nk] = max(dp[ni][j+1][nk], dp[i][j][k] + as[i]);
                }
                // i番目の数を選ばない
                dp[ni][j][k] = max(dp[ni][j][k], dp[i][j][k]);
            }
        }
    }
    
    cout << dp[n][m][0] << endl;
    
    return 0;
}
