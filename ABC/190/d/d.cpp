#include <stdio.h>
#include <stdlib.h>
#include <bits/stdc++.h>
#include <atcoder/all>
#define rng(i,a,b) for(int i=int(a);i<int(b);i++)
#define rep(i,b) rng(i,0,b)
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
    ll n;
    cin >> n;
    ll ans = 0LL;
    for(ll i=0LL; i*i<=2*n; i++){
        if(2*n%i==0){
            ll x = i;
            ll y = 2*n/i;
            if(x%2!=y%2){
                // ll a = (x-y+1)/2;
                // ll b = (x+y-1)/2;
                // ++ans;
            }
        }
    }
    cout << ans*2 << endl;
    
    return 0;
}