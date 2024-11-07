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
    ll k;
    cin >> n >> k;
    vector<ll> p(n);
    rep(i, n) {
        cin >> p[i];
        --p[i];
    }

    // 求める順列
    vector<ll> ans(n);
    // used[i] := iに対する答えをすでに持とめていればtrue
    vector<bool> used(n, false);
    rep(i, n){
        if(used[i]) continue;
        // iを含むサイクルを求める
        vector<ll> cycle;
        {
            int j = i;
            while(!used[j]){
                cycle.push_back(j);
                used[j] = true;
                j = p[j];
            }
        }
        // サイクルに対して答えを求める
        ll cycle_size = cycle.size();
        ll shift = atcoder::pow_mod(2, k, cycle_size);
        rep(j, cycle_size){
            ans[cycle[j]] = cycle[(j+shift)%cycle_size];
        }
    }
    rep(i, n) cout << ans[i]+1 << " ";
    cout << endl;
    
    return 0;
}