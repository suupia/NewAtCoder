#include <stdio.h>
#include <stdlib.h>
#include <bits/stdc++.h>
#include <atcoder/all>
using namespace std;
using mint = atcoder::modint998244353;
const int INF = 1<<30;
const long long INFL = 1LL<<60LL;

int main() {
    int n;
    cin >> n;
    vector<string> s(n);
    for (int i = 0; i < n; i++) cin >> s[i];

    bool condition1 = all_of(s.begin(), s.end(), [](const string& str) {
        return string("HDCS").find(str[0]) != string::npos;
    });
    bool condition2 = all_of(s.begin(), s.end(), [](const string& str) {
        return string("A23456789TJQK").find(str[1]) != string::npos;
    });
    // bool condition3 = true;
    // for(int i = 0; i < n; i++){
    //     for(int j = i + 1; j < n; j++){
    //         if(i != j && s[i] == s[j]) condition3 = false;
    //     }
    // }
    bool condition3 = (set<string>(s.begin(), s.end()).size() == n);
    auto ans = condition1 && condition2 && condition3 ? "Yes" : "No";
    cout << ans << endl;
     
    return 0;
}