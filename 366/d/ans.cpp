#include <bits/stdc++.h>
using namespace std;

int main(){
    int n;
    cin >> n;
    vector a(n, vector(n, vector(n,0)));
    for(int i=0; i<n; i++){
        for(int j=0; j<n; j++){
            for(int k=0; k<n; k++){
                cin >> a[i][j][k];
            }
        }
    }
    vector s(n+1, vector(n+1, vector(n+1, 0LL)));
    for(int i=0; i<n; i++){
        for(int j=0; j<n; j++){
            for(int k=0; k<n; k++){
                s[i+1][j+1][k+1] = s[i+1][j+1][k] + s[i+1][j][k+1] + s[i][j+1][k+1] - s[i][j][k+1] - s[i][j+1][k] - s[i+1][j][k] + s[i][j][k] + a[i][j][k];
            }
        }
    }
    int q;
    cin >> q;
    for (int i=0; i<q; ++i){
        int lx, rx, ly, ry, lz, rz;
        cin >> lx >> rx >> ly >> ry >> lz >> rz;
        lx--, ly--, lz--;
        cout << s[rx][ry][rz] - s[lx][ry][rz] - s[rx][ly][rz] - s[rx][ry][lz] + s[lx][ly][rz] + s[lx][ry][lz] + s[rx][ly][lz] - s[lx][ly][lz] << endl;
    }
}