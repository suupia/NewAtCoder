#include <iostream>
#include <vector>
#include <unordered_map>
#include <functional>

using namespace std;

// ハッシュ関数の定義
struct VectorHash {
    size_t operator()(const vector<int>& v) const {
        size_t hash = 0;
        for (int num : v) {
            hash ^= hash * 31 + std::hash<int>()(num);
        }
        return hash;
    }
};

// Function f
vector<int> f(const vector<int>& ps) {
    vector<int> result;
    for (int p : ps) {
        result.push_back(ps[p - 1]);
    }
    return result;
}

// Function to find the first appearance and cycle length
pair<int, int> findCycle(vector<int> ps) {
    unordered_map<vector<int>, int, VectorHash> seen;
    int count = 0;

    while (true) {
        if (seen.count(ps)) {
            // Return the first appearance and the cycle length
            return {seen[ps], count - seen[ps]};
        }
        seen[ps] = count;
        ps = f(ps);
        count++;
    }
}

int main() {
    int n;
    long long k;
    cin >> n >> k;
    
    vector<int> ps(n);
    for (int i = 0; i < n; i++) {
        cin >> ps[i];
    }

    // Find the first appearance and cycle length
    auto [firstAppearance, cycleLength] = findCycle(ps);
    
    // Calculate the remaining steps
    int remainingSteps = (k <= firstAppearance) ? k 
                                                : (k - firstAppearance) % cycleLength + firstAppearance;

    // Apply `f` for `remainingSteps` times
    for (int i = 0; i < remainingSteps; i++) {
        ps = f(ps);
    }

    // Output the final state
    for (int num : ps) {
        cout << num << " ";
    }
    cout << endl;

    return 0;
}
// TLEになった。。なので、そもそもの解放がTLEなんだと思う。
