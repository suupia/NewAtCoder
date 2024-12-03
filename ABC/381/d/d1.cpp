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
    vector<int> a(n);
    for (int i = 0; i < n; i++) cin >> a[i];

    int l; // Start index of the valid substring
    vector<int> last(n+1); // Keeps track of the last occurrence of each number

    // Initialize the last occurrence array
    for (int i = 0; i < n; i++) last[i+1] = -2;

    // Process substrings starting from even indices
    int even_ans = 0;
    l = 0; // Initial start index for even-indexed substrings
    for (int i = 0; (i+1) < n; i += 2) {
        // Check if the current pair is invalid
        if (a[i] != a[i+1]) {
            l = i + 2; // Move the start index forward
        } else {
            // Update start index based on previous occurrences of the current number
            l = max(l, last[a[i]] + 2);
        }
        // Update the maximum length of valid substrings
        even_ans = max(even_ans, i - l + 2);
        // Update the last occurrence of the current number
        last[a[i]] = i;
    }

    // Reinitialize the last occurrence array
    for (int i = 0; i < n; i++) last[i+1] = -2;

    // Process substrings starting from odd indices
    int odd_ans = 0;
    l = 1; // Initial start index for odd-indexed substrings
    for (int i = 1; (i+1) < n; i += 2) {
        // Check if the current pair is invalid
        if (a[i] != a[i+1]) {
            l = i + 2; // Move the start index forward
        } else {
            // Update start index based on previous occurrences of the current number
            l = max(l, last[a[i]] + 2);
        }
        // Update the maximum length of valid substrings
        odd_ans = max(odd_ans, i - l + 2);
        // Update the last occurrence of the current number
        last[a[i]] = i;
    }

    // Output the result
    cout << max(even_ans, odd_ans) << endl;

    return 0;
}
