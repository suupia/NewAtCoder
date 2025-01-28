import strutils

let N = stdin.readLine.parseInt
var sumA = newSeq[int](N + 1)
var sumB = newSeq[int](N + 1)

for i in 0..<N:
    let line = readLine(stdin).split()
    let c = parseInt(line[0])
    let p = parseInt(line[1])
    sumA[i + 1] = sumA[i] + (if c == 1: p else: 0)
    sumB[i + 1] = sumB[i] + (if c == 2: p else: 0)

let Q = readLine(stdin).parseInt

for i in 0..<Q:
    let line = readLine(stdin).split()
    let L = parseInt(line[0]) - 1
    let R = parseInt(line[1]) - 1
    echo sumA[R + 1] - sumA[L], " ", sumB[R + 1] - sumB[L]