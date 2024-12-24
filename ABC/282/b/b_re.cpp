#include <bits/stdc++.h>
#include <ranges>
#include <iostream>
using namespace std;

// Custom zip implementation
template <typename Range1, typename Range2>
auto zip(const Range1& range1, const Range2& range2) {
    vector<pair<typename Range1::value_type, typename Range2::value_type>> zipped;
    auto it1 = range1.begin();
    auto it2 = range2.begin();
    while (it1 != range1.end() && it2 != range2.end()) {
        zipped.emplace_back(*it1, *it2);
        ++it1;
        ++it2;
    }
    return zipped;
}

// Check if two strings can solve the problem using zip and all_of
bool canSolveWithPair(const string& s1, const string& s2) {
    auto zipped = zip(s1, s2);
    return all_of(zipped.begin(), zipped.end(), [](const auto& pair) {
        return pair.first == 'o' || pair.second == 'o';
    });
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
