n = int(input())
s = [input().strip() for _ in range(n)]

condition1 = all(card[0] in "HDCS" for card in s)
condition2 = all(card[1] in "A23456789TJQK" for card in s)
condition3 = len(set(s)) == n

print("Yes" if condition1 and condition2 and condition3 else "No")
