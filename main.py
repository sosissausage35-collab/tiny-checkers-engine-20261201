import json,os,urllib.request as q
U=os.environ["MAKEFUN_ENV_URL"]
N=[60000];O=[0]
M=0xFFFFFFFF
J=[[] for _ in range(32)];B=[[] for _ in range(32)];W=[[] for _ in range(32)];S=[[] for _ in range(32)];A=[[] for _ in range(32)];C=[[] for _ in range(32)]
for i in range(32):
 r=i>>2;f=(i&3)*2+(r&1)
 for dr,df in((1,-1),(1,1),(-1,-1),(-1,1)):
  a,b=r+dr,f+df;c,d=r+2*dr,f+2*df
  if 0<=c<8 and 0<=d<8:
   m=a*4+(b>>1);j=c*4+(d>>1);J[i].append((m,j));(B if dr>0 else W)[i].append((m,j))
  if 0<=a<8 and 0<=b<8:
   j=a*4+(b>>1);S[i].append(j);(A if dr>0 else C)[i].append(j)
def g(bm,bk,wm,wk,t,c=0):
 if t:mm,mk,om,ok=bm,bk,wm,wk
 else:mm,mk,om,ok=wm,wk,bm,bk
 me=mm|mk;em=M^me^om^ok;u=[]
 def j(s,Q,p):
  a,b,c,d=Q;op_=c|d if t else a|b;em_=M^a^b^c^d;k=(b if t else d)>>s&1;T=J[s] if k else(B[s] if t else W[s]);z=0
  for m,v in T:
   if(op_>>m&1)and(em_>>v&1):
    z=1;e=list(Q);o=0 if t else 2;x=1<<s;y=1<<v;w=o+(1 if k else 0)
    e[2-o]&=~(1<<m);e[3-o]&=~(1<<m);e[w]=e[w]&~x|y
    h=(not k)and(v>=28 if t else v<4)
    if h:
     e[o]&=~y;e[o+1]|=y;u.append((p+(v,),)+tuple(e))
    else:j(v,tuple(e),p+(v,))
  if not z and len(p)>1:u.append((p,)+Q)
 while me:
  l=me&-me;s=l.bit_length()-1;me^=l;j(s,(bm,bk,wm,wk),(s,))
 if u or c:return u
 me=mm|mk
 while me:
  l=me&-me;s=l.bit_length()-1;me^=l;k=(bk if t else wk)>>s&1
  for v in(S[s] if k else(A[s] if t else C[s])):
   if em>>v&1:
    e=[bm,bk,wm,wk];x=1<<s;y=1<<v;o=0 if t else 2;w=o+(1 if k else 0);e[w]=e[w]&~x|y
    h=(not k)and(v>=28 if t else v<4)
    if h:e[o]&=~y;e[o+1]|=y
    u.append(((s,v),)+tuple(e))
 return u
PM=[3,5,5,3,4,6,6,4,8,10,10,8,12,14,14,12,16,18,18,16,20,22,22,20,24,26,26,24,28,30,30,28]
PK=[-1,1,2,0,1,3,2,0,1,3,4,2,3,5,4,2,3,5,4,2,1,3,4,2,1,3,2,0,-1,1,2,0]
def E(a,b,c,d):
 e=0;k=226-bin(a|b|c|d).count("1")*4
 for x,v,T in((a,100,PM),(b,k,PK),(c,-100,PM),(d,-k,PK)):
  while x:
   l=x&-x;s=l.bit_length()-1;x^=l;e+=v+T[31-s if v<0 else s]
 return e
T={};Z=[0];G=[0]*16
class X(Exception):pass
def V(bm,bk,wm,wk,t,a,b):
 Z[0]+=1
 if Z[0]>N[0]:raise X
 e=E(bm,bk,wm,wk)*(1 if t else -1)
 if e>=b:return b
 if e>a:a=e
 for m in g(bm,bk,wm,wk,t,1):
  v=-V(m[1],m[2],m[3],m[4],not t,-b,-a)
  if v>=b:return b
  if v>a:a=v
 return a
def R(bm,bk,wm,wk,t,d,a,b,w):
 Z[0]+=1
 if Z[0]>N[0]:raise X
 k=(bm,bk,wm,wk,t);y=T.get(k)
 if y and y[0]>=d:
  _,v,f,_=y
  if f==0:return v
  if f==1 and v>=b:return b
  if f==2 and v<=a:return a
 if d<=0:return V(bm,bk,wm,wk,t,a,b)
 m=g(bm,bk,wm,wk,t)
 if not m:return -100000-d
 if d>2 and b<99000 and bin(bm|bk|wm|wk).count("1")>9:
  for z in m:
   if len(z[0])>2 or z[0][1]-z[0][0]in(6,8,10,-6,-8,-10):break
  else:
   v=-R(bm,bk,wm,wk,not t,d-3,-b,1-b,w+1)
   if v>=b:return b
 m.sort(key=lambda z:(0,0)if y and z[0]==y[3] else(1,-len(z[0]))if z[0][1]-z[0][0]in(6,8,10,-6,-8,-10)else(2,0)if z[0]==G[w]else(3,0))
 s=-100000;p=m[0][0];c=a
 for z in m:
  v=-R(z[1],z[2],z[3],z[4],not t,d-1,-b,-c,w+1)
  if v>s:s=v;p=z[0]
  if v>c:c=v
  if c>=b:
   h=z[0]
   if len(h)==2 and h[1]-h[0]not in(6,8,10,-6,-8,-10):G[w]=h
   break
 T[k]=(d,s,0 if s<=a else 1 if s>=b else 2,p)
 return s
def H(bm,bk,wm,wk,t):
 m=g(bm,bk,wm,wk,t)
 if not m:return None
 if len(m)==1:return m[0][0]
 p=m[0][0];T.clear();Z[0]=0
 N[0]=60000 if O[0]<15e6 else 20000
 for d in range(1,15):
  try:
   m.sort(key=lambda z:0 if z[0]==p else 1);s=-100000;c=-100000;r=p
   for z in m:
    v=-R(z[1],z[2],z[3],z[4],not t,d-1,-100000,-c,1)
    if v>s:s=v;r=z[0]
    if v>c:c=v
   p=r
  except X:break
 O[0]+=Z[0]
 return p
def Y(p,b):
 try:
  r=q.Request(U+p,data=json.dumps(b).encode())
  with q.urlopen(r) as s:return json.load(s)
 except Exception:raise
while 1:
 a=Y("/game",{})
 if a["status"]=="done":break
 while a["status"]=="your_move":
  s=a["position"].split();D=[0,0,0,0]
  for i,ch in enumerate(s[0]):
   j="bBwW".find(ch)
   if j>=0:D[j]|=1<<i
  bm,bk,wm,wk=D;t=s[1]=="b";v=H(bm,bk,wm,wk,t)
  mv="".join("abcdefgh"[(x&3)*2+((x>>2)&1)]+str((x>>2)+1)for x in v) if v else a["legal_moves"][0]
  if mv not in a["legal_moves"]:mv=a["legal_moves"][0]
  a=Y("/move",{"game":a["game"],"move":mv})
