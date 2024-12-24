#include <bits/stdc++.h>
#include <atcoder/all>
using namespace std;
using mint = atcoder::modint998244353;
const int INF = 1 << 30;
const long long INFL = 1LL << 60LL;

// Check if two strings can solve the problem using the given pair logic
bool canSolveWithPair(const string& s1, const string& s2) {
    for (size_t i = 0; i < s1.size(); ++i) {
        if (!(s1[i] == 'o' || s2[i] == 'o')) {
            return false;
        }
    }
    return true;
}

int main() {
    int n, m;
    cin >> n >> m;
    vector<string> ss(n);
    
    // Input the strings
    for (int i = 0; i < n; ++i) {
        cin >> ss[i];
    }

    // Generate all unique pairs and check if they satisfy the condition
    int ans = 0;
    for (int i = 0; i < n; ++i) {
        for (int j = i + 1; j < n; ++j) { // Only consider pairs (i, j) where i < j
            if (canSolveWithPair(ss[i], ss[j])) {
                ++ans;
            }
        }
    }

    // Output the result
    cout << ans << endl;

    return 0;
}