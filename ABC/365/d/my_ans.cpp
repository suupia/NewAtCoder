#include <iostream>
#include <array>
#include <algorithm>

int main() {
    using namespace std;
    unsigned n;
    cin >> n;
    string s;
    cin >> s;
    array<unsigned, 3> dp{}; // dpは [0, 0, 0] で初期化される
    auto&& [rock, scissors, paper]{dp};  // 構造化束縛。例えば、unsigned& rock = dp[0];
    // 例えば、rockは直前に出した手が rock のときの勝ち数の最大値

    for(const auto c : s){
        // 直前に出していなかった手のうち、勝ち数の最大値を取る
        // 例えば、直前に出した手が R だった場合、scissors と paper の勝ち数の最大値を取る
        dp = {max(scissors, paper), max(rock, paper), max(rock, scissors)};

        // 負ける手を出すことはできないので、その手は勝ち数の最大値を 0 にする
        // 勝つ手を出したら最大値 +1
        if (c == 'R') {
            scissors = 0;
            ++paper;
        } else if (c == 'S') {
            paper = 0;
            ++rock;
        } else if (c == 'P') {
            rock = 0;
            ++scissors;
        }
    }
    cout << ranges::max(dp) << endl;
    return 0;
}