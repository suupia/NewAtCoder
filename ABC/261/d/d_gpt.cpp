#include <stdio.h>
#include <stdlib.h>
#include <bits/stdc++.h>
#include <atcoder/all>
#define rng(i,a,b) for(int i=int(a);i<int(b);i++)
#define rep(i,b) rng(i,0,b)
void debug_out() { std::cout << std::endl; }
template <typename Head, typename... Tail>
void debug_out(Head H, Tail... T) { std::cout << H << " "; debug_out(T...); }
#ifdef _DEBUG
#define debug(...) debug_out(__VA_ARGS__)
#else
#define debug(...) 
#endif
using namespace std;
using namespace atcoder;
using ll = long long;
using P = pair<ll, ll>;
using Pos = array<int, 2>;
using mint = modint998244353;
const int INF = 1<<30;
const ll INFL = 1LL<<60LL;
const int nill = -1;
template<class T> inline bool chmin(T& a, T b) { if (a > b) { a = b; return true; } return false; }
template<class T> inline bool chmax(T& a, T b) { if (a < b) { a = b; return true; } return false; }

int main() {
    ll n, m;
    cin >> n >> m;
    vector<ll> xs(n);
    rep(i, n) cin >> xs[i];

    map<ll, ll> mp;
    rep(i, m) {
        ll c, y;
        cin >> c >> y;
        mp[c] = y;
    }

    vector<vector<ll>> dp(n+1, vector<ll>(n+1, -INFL));
    dp[0][0] = 0;

    rep(i, n) {
        rep(j, i+1) {
            // 裏が出た場合、連続がリセットされる
            chmax(dp[i+1][0], dp[i][j]);
            // 表が出た場合、連続回数が増える
            chmax(dp[i+1][j+1], dp[i][j] + xs[i] + mp[j+1]);
        }
    }

    cout << *max_element(dp[n].begin(), dp[n].end()) << endl;

    return 0;
}
