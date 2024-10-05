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
    int n;
    cin >> n;
    const ll t_max = 101010;
    vector<ll> x(t_max), a(t_max);
    rep(i,n){
        ll t, xx ,aa;
        cin >> t >> xx >> aa;
        x[t] = xx;
        a[t] = aa;
    }

    vector dp(t_max, vector<ll>(5, -INFL));
    dp[0][0] = 0;
    rep(t, t_max-1){
        rep(i,5){
            dp[t+1][i] = dp[t][i];
            if(i!=0) chmax(dp[t+1][i], dp[t][i-1]);
            if(i!=4) chmax(dp[t+1][i], dp[t][i+1]);
        }
        dp[t+1][x[t+1]] += a[t+1];
    }
    ll ans = 0LL;
    rep(i,5){
        ans = max(ans, dp[t_max-1][i]); 
    }
    cout << ans << endl;
    
    return 0;
}