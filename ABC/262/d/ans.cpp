#include <bits/stdc++.h>
#include <atcoder/modint>
using namespace std;
using namespace atcoder;
using mint = modint998244353;

int main(){
    int n;
    cin >> n;
    vector<int> a(n);
    for(int i=0;i<n;i++) cin >> a[i];

    mint ans = 0;
    for(int i=1;i<=n;i++){
        vector dp(n+1,vector(i+1,vector<mint>(i,0)));
        dp[0][0][0] = 1;
        for(int j=0;j<n;j++){   
            for(int k=0;k<=i;k++){
                for(int l=0;l<i;l++){
                    dp[j+1][k][l] += dp[j][k][l];
                    if(k!=i)dp[j+1][k+1][(l+a[j])%i] += dp[j][k][l];
                }
            }
        }
        ans += dp[n][i][0];
    }

    cout << ans.val() << endl;
    return 0;
}