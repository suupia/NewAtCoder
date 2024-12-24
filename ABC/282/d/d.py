from collections import deque, defaultdict

def is_bipartite_graph(G, v, color, cur=0):
    color[v] = cur
    for next_v in G[v]:
        if color[next_v] != -1:
            if color[next_v] == cur:
                return False
            continue
        if not is_bipartite_graph(G, next_v, color, 1 - cur):
            return False
    return True

def make_bipartite_graph(G, v, color, cur=0):
    color[v] = cur
    for next_v in G[v]:
        if color[next_v] != -1:
            continue
        make_bipartite_graph(G, next_v, color, 1 - cur)
    return color

def main():
    import sys
    input = sys.stdin.read
    data = input().split()

    n, m = int(data[0]), int(data[1])
    G = defaultdict(list)

    idx = 2
    for _ in range(m):
        u, v = int(data[idx]), int(data[idx + 1])
        idx += 2
        u -= 1
        v -= 1
        G[u].append(v)
        G[v].append(u)

    color = [-1] * n

    if not is_bipartite_graph(G, 0, color):
        print(0)
        return

    color = [-1] * n
    make_bipartite_graph(G, 0, color)

    ans = 0
    for i in range(n):
        if color[i] == 0:
            continue
        cnt = 0
        for next_v in G[i]:
            if color[next_v] == 1:
                cnt += 1
        ans += cnt

    print(ans)

if __name__ == "__main__":
    main()