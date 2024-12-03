#include <bits/stdc++.h>
using namespace std;

int main()
{
	long long a, b, c, d, e, f;
	cin >> a >> b >> c >> d >> e >> f;
    const long long m = 998244353LL;

	a %= m;
	b %= m;
	c %= m;
	d %= m;
	e %= m;
	f %= m;

	long long abc = (a * b % m) * c % m;
	long long def = (d * e % m) * f % m;

	cout << (((abc - def) % m) + m) % m << endl;
}