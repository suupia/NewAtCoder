#include <bits/stdc++.h>
using namespace std;

int main(){
    int n;
    cin >> n;
    vector<vector<vector<int>>> a(n, vector<vector<int>>(n, vector<int>(n, 0)));
    for(int i = 0; i < n; i++){
        for(int j = 0; j < n; j++){
            for(int k = 0; k < n; k++){
                cin >> a[i][j][k];
            }
        }
    }
    vector<vector<vector<long long>>> s(n + 1, vector<vector<long long>>(n + 1, vector<long long>(n + 1, 0LL)));

    // x方向の和をとる
    for(int i = 1; i <= n; i++){
        for(int j = 1; j <= n; j++){
            for(int k = 1; k <= n; k++){
                s[i][j][k] = s[i - 1][j][k] + a[i - 1][j - 1][k - 1];
            }
        }
    }

    // y方向の和をとる
    for(int i = 1; i <= n; i++){
        for(int j = 1; j <= n; j++){
            for(int k = 1; k <= n; k++){
                s[i][j][k] += s[i][j - 1][k];
            }
        }
    }

    // z方向の和をとる
    for(int i = 1; i <= n; i++){
        for(int j = 1; j <= n; j++){
            for(int k = 1; k <= n; k++){
                s[i][j][k] += s[i][j][k - 1];
            }
        }
    }

    // sを出力する
    // for(int i = 0; i <= n; i++){
    //     for(int j = 0; j <= n; j++){
    //         for(int k = 0; k <= n; k++){
    //             cout << s[i][j][k] << " ";
    //         }
    //         cout << endl;
    //     }
    //     cout << endl;
    // }

    // クエリを処理する
    int q;
    cin >> q;
    for(int i = 0; i < q; i++){
        int lx, rx, ly, ry, lz, rz;
        cin >> lx >> rx >> ly >> ry >> lz >> rz;
        lx--, ly--, lz--;
        cout << s[rx][ry][rz] - s[lx][ry][rz] - s[rx][ly][rz] - s[rx][ry][lz] + s[lx][ly][rz] + s[lx][ry][lz] + s[rx][ly][lz] - s[lx][ly][lz] << endl;
    }

    return 0;
}
