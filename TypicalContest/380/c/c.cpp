#include <stdio.h>
#include <stdlib.h>
#include <bits/stdc++.h>
#include <atcoder/all>
using namespace std;
using mint = atcoder::modint998244353;
const int INF = 1<<30;
const long long INFL = 1LL<<60LL;

// Helper function to convert a string to a vector of integers
vector<int> stringToDigits(const string &s) {
    vector<int> digits;
    for (char c : s) {
        digits.push_back(c - '0');
    }
    return digits;
}

// Helper function to group elements with the same value
vector<pair<int, int>> findGroups(const vector<int> &digits) {
    vector<pair<int, int>> groups; // (start index, length)
    int n = digits.size();
    int start = -1;

    for (int i = 0; i < n; ++i) {
        if (digits[i] == 1 && (i == 0 || digits[i - 1] == 0)) {
            start = i; // Start of a new group
        }
        if (start != -1 && (i == n - 1 || digits[i + 1] == 0)) {
            groups.emplace_back(start, i - start + 1); // Add the group
            start = -1;
        }
    }

    return groups;
}

int main() {
    int n, k;
    cin >> n >> k;
    string s;
    cin >> s;

    vector<int> digits = stringToDigits(s);

    // Find all groups of consecutive '1's
    vector<pair<int, int>> groups = findGroups(digits);

    // Extract indices and lengths for the required groups
    int k_1Index = groups[k - 2].first;
    int k_1Length = groups[k - 2].second;
    int kIndex = groups[k - 1].first;
    int kLength = groups[k - 1].second;
    int k_1IndexLast = k_1Index + k_1Length;
    int k_1ZeroLength = kIndex - k_1IndexLast;

    // Construct the result
    vector<int> ans(n);
    for (int i = 0; i < n; ++i) {
        if (i < k_1Index) {
            ans[i] = digits[i];
        } else if (k_1IndexLast <= i && i < k_1IndexLast + kLength) {
            ans[i] = 1;
        } else if (k_1IndexLast + kLength <= i && i < k_1IndexLast + kLength + k_1ZeroLength) {
            ans[i] = 0;
        } else {
            ans[i] = digits[i];
        }
    }

    // Output the result
    for (int x : ans) {
        cout << x;
    }
    cout << endl;

    return 0;
}