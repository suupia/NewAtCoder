#include <stdio.h>
#include <stdlib.h>
#include <bits/stdc++.h>
#include <atcoder/all>
using namespace std;
using mint = atcoder::modint998244353;
const int INF = 1<<30;
const long long INFL = 1LL<<60LL;

// [すべてのマスに1個ずつ石を置くことができる条件]
// 必要十分条件は
// 「A1+A2+...+An = N かつ 任意のi=1,2,...,nに対してマス1,2,...,iにある石の個数の合計がi個以上」
// である。
// 前半の条件は、石が足りることを保証している
// 後半の条件は、すべてのマスに対して石があることを保証している

// 後半の条件が満たされることは以下の手順でO(M)で確認できる
// 任意のi=1,2,...,nに対してマス1,2,...,iにある石の個数の合計を調べようとした時、石の合計が変化するiは
// X1,X2,...,XmのM個である。
// よって、i=X1-1,X2-1,...,Xm-1について確認するだけで十分である。
// (-1となっているのは、合計が変化するところに注目しているため)
// 番号がi以下のマスの石の総和を求めやすくするために、X1<X2<...<Xmとなるようにソートしておき、累積和を求めていく。

// [必要な操作回数の最小値の求め方]
// それぞれの石に対して、その石が置かれていたマスの番号と置かれるべきマスの番号を考える。
// 重要な事実として、「操作を1回行うと、すべての石のマスの番号の総和が1増える」がある。
// したがって、（すべての石の置かれるべきマスの番号の総和）-（すべての石の置かれているマスの番号の総和）が答えとなる。
// つまり、(1+2+...+N) - (X1*A1+X2*A2+...+Xm*Am)が答えとなる。

int main() {
    long long n;
    int m;
    cin >> n >> m;
    vector<pair<int, long long>> xa(m);
    for(int i = 0; i < m; i++) {
        cin >> xa[i].first;
    }
    for(int i = 0; i < m; i++) {
        cin >> xa[i].second;
    }
    ranges::sort(xa);
    long long stone_sum = 0LL, sum_x_mul_a = 0LL;
    for(int i = 0; i < m; i++) {
        // 任意のi=1,2,...,nに対してマス1,2,...,iにある石の個数の合計がi個以上であることを確認（i=X1-1,X2-1,...,Xm-1について確認するだけで十分)
        if(stone_sum < xa[i].first - 1) {
            cout << -1 << endl;
            return 0;
        }
        stone_sum += xa[i].second;
        sum_x_mul_a += xa[i].first * xa[i].second;
    }
    // A1+A2+...+An = Nであることを確認 
    if(stone_sum != n) {
        cout << -1 << endl;
        return 0;
    }
    // (1+2+...+N) - (X1*A1+X2*A2+...+Xm*Am)が答え
    cout << (n*(n+1)/2 - sum_x_mul_a) << endl;
    
    return 0;
}