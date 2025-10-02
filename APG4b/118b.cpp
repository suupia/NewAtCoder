#include <bits/stdc++.h>
using namespace std;

int main() {
  int n, m;
  cin >> n >> m;
  vector<int> a(n);

  for (int i = 0; i < n; i++) {
    int k;
    cin >> k;
    for (int j = 0; j < k; j++) {
        int a_in;
        cin >> a_in;
        a.push_back(a_in);
    }
  }

  int ans = 0;
  for(int i = 0; i < m; i++){
    int i_count = std::count(a.begin(), a.end(), i+1);
    if(i_count == n){
      ans++;
    }
  }
  cout << ans << endl;

}
