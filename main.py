import json,os,sys,urllib.request as u
E=os.environ.get("MAKEFUN_ENV_URL") or sys.exit(1)
F="abcdefgh"
NAMES=[F[(i&3)*2+(i>>2&1)]+str((i>>2)+1) for i in range(32)]
IDX={n:i for i,n in enumerate(NAMES)}
R=tuple(i>>2 for i in range(32))
C=tuple((i&3)*2+(i>>2&1) for i in range(32))
NB=[]
for i in range(32):
 r=R[i];f=C[i];t=[]
 for d in (1,-1):
  for e in (-1,1):
   r2=r+d;f2=f+e;r3=r+2*d;f3=f+2*e
   j=r2*4+f2//2 if 0<=r2<8 and 0<=f2<8 else -1
   k=r3*4+f3//2 if 0<=r3<8 and 0<=f3<8 else -1
   t.append((d,j,k))
 NB.append(tuple(t))
NB=tuple(NB)
MID=[-1]*1024
for a in range(32):
 for z in range(32):
  if abs(R[z]-R[a])==2 and abs(C[z]-C[a])==2:
   MID[a*32+z]=(R[a]+R[z])//2*4+(C[a]+C[z])//2//2
MID=tuple(MID)
PM=[];PW=[];PK=[]
for i in range(32):
 r=R[i];f=C[i];c=8 if 2<f<6 and 2<r<6 else 0
 PM.append(r*8+c+(12 if r==0 else 0))
 PW.append((7-r)*8+c+(12 if r==7 else 0))
 PK.append(4 if c else 0)
PM=tuple(PM);PW=tuple(PW);PK=tuple(PK)
T={}
KL=[[0,0] for _ in range(256)]
N=0
LIM=16000
class X(Exception):pass
def post(p,b):
 r=u.Request(E+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 try:
  with u.urlopen(r) as x:return json.load(x)
 except Exception as e:
  if hasattr(e,"code"):return None
  sys.exit(1)
def jmp(b,i,p,s):
 o=[]
 for d,j,k in NB[i]:
  if k>=0 and (d==s or abs(p)==2) and b[j]*s<0 and not b[k]:
   n=b[:];n[i]=0;n[j]=0;n[k]=p
   if abs(p)==1 and R[k]==(7 if s>0 else 0):o.append((i,k))
   else:
    q=jmp(n,k,p,s)
    o+=[(i,)+t for t in q] if q else [(i,k)]
 return o
def gen(b,s):
 c=[]
 for i,p in enumerate(b):
  if p*s>0:c+=jmp(b,i,p,s)
 if c:return c
 m=[]
 for i,p in enumerate(b):
  if p*s>0:
   for d,j,k in NB[i]:
    if j>=0 and (d==s or abs(p)==2) and not b[j]:m.append((i,j))
 return m
def app(b,m,s):
 n=b[:];p=n[m[0]];n[m[0]]=0
 for a,z in zip(m,m[1:]):
  q=MID[a*32+z]
  if q>=0:n[q]=0
 n[m[-1]]=2*s if abs(p)==1 and R[m[-1]]==(7 if s>0 else 0) else p
 return n
def ev(b,s):
 t=0;n=0
 for i,p in enumerate(b):
  if p:
   n+=1
   if p==1:t+=100+PM[i]
   elif p==2:t+=300+PK[i]
   elif p==-1:t-=100+PW[i]
   else:t-=300+PK[i]
 if n<=12:t+=t>>2
 return t*s
def sr(b,s,d,a,be,y,q):
 global N
 N+=1
 if N>LIM:raise X
 k=(tuple(b),s);e=T.get(k);bm=None
 if d>0 and e and e[0]>=d:
  if e[2]==0:return e[1]
  if e[2]==1 and e[1]>=be:return e[1]
  if e[2]==2 and e[1]<=a:return e[1]
  bm=e[3]
 mv=gen(b,s)
 if not mv:return -9999+y
 if d<=0:
  v=ev(b,s)
  cs=[m for m in mv if abs(R[m[1]]-R[m[0]])==2]
  if not cs or q<=0:return v
  mv=cs;mv.sort(key=lambda m:-len(m))
 else:
  v=-10**9
  mv.sort(key=lambda m:(m!=bm,m not in KL[y],-len(m),-(abs(b[m[0]])==1 and R[m[-1]]==(7 if s>0 else 0))))
 ao=a
 for m in mv:
  w=-sr(app(b,m,s),-s,d-1,-be,-a,y+1,q-1 if d<=0 else q)
  if w>v:v=w;bm=m
  if v>a:a=v
  if a>=be:
   if d>0 and len(m)==2:
    kl=KL[y]
    if m!=kl[0]:kl.insert(0,m);del kl[2:]
   break
 if d>0:
  f=0 if v>ao and v<be else (1 if v>=be else 2)
  T[k]=(d,v,f,bm)
 return v
def root(b,s,ms,d):
 a=-10**9;bm=ms[0]
 for m in ms:
  v=-sr(app(b,m,s),-s,d-1,-10**9,-a,1,8)
  if v>a:a=v;bm=m
 return bm
def choose(b,s,legal):
 global N
 if len(legal)==1:return legal[0]
 if len(T)>150000:T.clear()
 ms=[tuple(IDX[m[j:j+2]] for j in range(0,len(m),2)) for m in legal]
 N=0;d=1;bm=ms[0]
 while N<LIM and d<=40:
  try:bm=root(b,s,ms,d)
  except X:break
  d+=1
  ms.remove(bm);ms.insert(0,bm)
 return "".join(NAMES[i] for i in bm)
while True:
 g=post("/game",{})
 if g.get("status")=="done":break
 while g.get("status")=="your_move":
  ps=g["position"].split()
  b=[{".":0,"b":1,"B":2,"w":-1,"W":-2}[c] for c in ps[0]]
  s=1 if ps[1]=="b" else -1
  try:mv=choose(b,s,g["legal_moves"])
  except Exception:mv=g["legal_moves"][0]
  h=post("/move",{"game":g["game"],"move":mv})
  if h is None:
   h=post("/move",{"game":g["game"],"move":g["legal_moves"][0]})
  if h is None:sys.exit(1)
  g=h
 print(f"game {g['game']}: {g['outcome']} by {g['reason']}",file=sys.stderr)
print(f"done: {g.get('wins')} won, {g.get('draws')} drawn, {g.get('losses')} lost",file=sys.stderr)
