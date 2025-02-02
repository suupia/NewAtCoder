## import sys
## sys.setrecursionlimit(10**6)
## from functools import lru_cache
## from fractions import Fraction
## 
## def expected_value(n, p, q):
##     if n == 1:
##         return Fraction(1)
##     return n * (p ** n) + sum((k + expected_value(n - 1, p, q)) * (p ** (k - 1)) * q for k in range(1, n + 1))
## 
## @lru_cache(None)
## def memo_expected_value(n, p, q):
##     if n == 1:
##         return Fraction(1)
##     return n * (p ** n) + sum((k + memo_expected_value(n - 1, p, q)) * (p ** (k - 1)) * q for k in range(1, n + 1))
## 
## @lru_cache(None)
## def memo_expected_value2(n, p, q):
##     if n == 1:
##         return Fraction(1)
##     return n * (p ** n) + q * ((1 - p ** n) / (1 - p) ** 2 - n * p ** n / (1 - p)) + q * sum((memo_expected_value2(n - 1, p, q)) * (p ** (k - 1)) for k in range(1, n + 1))
## 
## def main():
##     n = int(input())
##     p = Fraction(99, 100)
##     q = Fraction(1, 100)
##     result = memo_expected_value2(n, p, q)
##     print(float(result))
## 
## if __name__ == "__main__":
##     main()
import sys

sys.setrecursionlimit(10**6)
from functools import lru_cache


def expected_value(n, p, q):
    if n == 1:
        return 1
    return n * (p**n) + sum(
        (k + expected_value(n - 1, p, q)) * (p ** (k - 1)) * q for k in range(1, n + 1)
    )


@lru_cache(None)
def memo_expected_value(n, p, q):
    if n == 1:
        return 1
    return n * (p**n) + sum(
        (k + memo_expected_value(n - 1, p, q)) * (p ** (k - 1)) * q
        for k in range(1, n + 1)
    )


@lru_cache(None)
def memo_expected_value2(n, p, q):
    if n == 1:
        return 1
    return (
        n * (p**n)
        + q * ((1 - p**n) / (1 - p) ** 2 - n * p**n / (1 - p))
        + q
        * sum(
            (memo_expected_value2(n - 1, p, q)) * (p ** (k - 1))
            for k in range(1, n + 1)
        )
    )


def main():
    n = int(input())
    p = 99 / 100
    q = 1 / 100
    result = memo_expected_value2(n, p, q)
    print(result)


if __name__ == "__main__":
    main()
