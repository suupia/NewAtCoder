#include <bits/stdc++.h>
#include <atcoder/all>
#define rng(i,a,b) for(int i=int(a);i<int(b);i++)
#define rep(i,b) rng(i,0,b)
using namespace std;
using ll = long long;
const int INF = 1<<30;

// Miss the test case of 4
int main() {
    // Input
    ll N, M;
    cin >> N >> M;

    vector<ll> maxBlackRow(N + 1, 0); // max black position in each row
    vector<ll> minWhiteRow(N + 1, N + 1);  // min white position in each row
    vector<ll> maxBlackCol(N + 1, 0); // max black position in each column
    vector<ll> minWhiteCol(N + 1, N + 1);  // min white position in each column

    bool valid = true;

    rep(i, M) {
        ll x, y;
        char c;
        cin >> x >> y >> c;

        // Check constraints before updating arrays
        if (c == 'B') {
            if (minWhiteCol[y] <= x || minWhiteRow[x] <= y) {
                valid = false;
                // cout << "minWhiteCol[" << y << "] = " << minWhiteCol[y] << endl;
                // cout << "minWhiteRow[" << x << "] = " << minWhiteRow[x] << endl;
                // cout << "x = " << x << ", y = " << y << endl;
                break;
            }
            // Update maximum black positions
            maxBlackRow[x] = max(maxBlackRow[x], y);
            maxBlackCol[y] = max(maxBlackCol[y], x);
        } else if (c == 'W') {
            if (maxBlackCol[y] >= x || maxBlackRow[x] >= y) {
                valid = false;
                // cout << "maxBlackCol[" << y << "] = " << maxBlackCol[y] << endl;
                // cout << "maxBlackRow[" << x << "] = " << maxBlackRow[x] << endl;
                // cout << "x = " << x << ", y = " << y << endl;
                break;
            }
            // Update minimum white positions
            minWhiteRow[x] = min(minWhiteRow[x], y);
            minWhiteCol[y] = min(minWhiteCol[y], x);
        }
    }

    // Output result
    cout << (valid ? "Yes" : "No") << endl;

    return 0;
}
