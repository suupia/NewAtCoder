def p(i):
  t=a[3*i:3*i+3].count(1)
  v=+(t>1)
  c=sorted(d[j] for j in range(3*i,3*i+3) if a[j]==v)
  if 0<t<3:return v,c[0]
  return v,c[0]+c[1]
n=int(input())
l=3**n
a=[+(c=="1") for c in input()]
d=[1 for i in range(l)]
while l>1:
  # print(a[:l],d[:l],l)
  for i in range(l//3):a[i],d[i]=p(i)
  l//=3
print(d[0])
