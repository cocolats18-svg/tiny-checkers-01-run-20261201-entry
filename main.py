import json,os,sys,urllib.request
U=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("no env")
FL="abcdefgh"
R=[i//4 for i in range(32)]
F=[(i%4)*2+i//4%2 for i in range(32)]
def sq(f,r):
 return r*4+(f-r%2)//2 if 0<=f<8 and 0<=r<8 and not (f+r)%2 else -1
D=[(1,1),(-1,1),(1,-1),(-1,-1)]
JM=[];ST=[];MD=[-1]*1024
for _i in range(32):
 JM.append([(sq(F[_i]+df,R[_i]+dr),sq(F[_i]+2*df,R[_i]+2*dr)) for df,dr in D])
 ST.append([sq(F[_i]+df,R[_i]+dr) for df,dr in D])
 for _a in range(32):
  for _b in range(32):
   if abs(R[_a]-R[_b])==2 and abs(F[_a]-F[_b])==2:MD[_a*32+_b]=sq((F[_a]+F[_b])//2,(R[_a]+R[_b])//2)
B=[0]*32
S=[1]
TT={}
ND=[0]
LM=[6000]
PT=[4,2,5,9,14,19,25,35]
PM=[100+PT[R[i]]+3-abs(2*F[i]-7)//2 for i in range(32)]
def ds(i,p):
 return JM[i] if abs(p)==2 else JM[i][:2] if p==1 else JM[i][2:]
def st(i,p):
 return ST[i] if abs(p)==2 else ST[i][:2] if p==1 else ST[i][2:]
def jp(i,p,pa):
 r=[]
 for m,l in ds(i,p):
  if m>=0 and l>=0 and B[m]*S[0]<0 and not B[l]:
   q=B[m];B[m]=0;B[i]=0;B[l]=p
   if (p==1 and R[l]==7) or (p==-1 and R[l]==0):r.append(pa+(l,))
   else:
    e=jp(l,p,pa+(l,));r.extend(e or [pa+(l,)])
   B[l]=0;B[i]=p;B[m]=q
 return r
def gen():
 c=[]
 for i,p in enumerate(B):
  if p*S[0]>0:c.extend(jp(i,p,(i,)))
 if c:return c,1
 m=[]
 for i,p in enumerate(B):
  if p*S[0]>0:
   for j in st(i,p):
    if j>=0 and not B[j]:m.append((i,j))
 return m,0
def do(m):
 p=B[m[0]];cp=[]
 for a,b in zip(m,m[1:]):
  c=MD[a*32+b];cp.append((c,B[c]));B[c]=0
 B[m[0]]=0;B[m[-1]]=p
 k=(p==1 and R[m[-1]]==7) or (p==-1 and R[m[-1]]==0)
 if k:B[m[-1]]=p*2
 return p,cp,k
def un(m,p,cp,k):
 B[m[0]]=p;B[m[-1]]=0
 for c,q in cp:B[c]=q
def ev():
 t=0;n=0
 for i,p in enumerate(B):
  if p==1:t+=PM[i];n+=1
  elif p==-1:t-=PM[31-i];n+=1
  elif p==2:t+=205;n+=1
  elif p==-2:t-=205;n+=1
 return t+t*(24-n)//40
class AB(Exception):pass
def sr(d,a,b,pl):
 ND[0]+=1
 if ND[0]>LM[0]:raise AB
 ms,cp=gen()
 if not ms:return -99999+pl
 if d<=0 and not cp:return ev()*S[0]
 key=(tuple(B),S[0])
 e=TT.get(key);bm=None
 if e and e[0]>=d:
  if e[2]==0:return e[1]
  if e[2]==1:a=max(a,e[1])
  else:b=min(b,e[1])
  if a>=b:return e[1]
  bm=e[3]
 ms.sort(key=lambda m:(m!=bm,-len(m)))
 a0=a;bs=-999999;bb=None
 for m in ms:
  p,cp2,k=do(m);S[0]=-S[0]
  try:v=-sr(d-1,-b,-a,pl+1)
  except AB:S[0]=-S[0];un(m,p,cp2,k);raise
  S[0]=-S[0];un(m,p,cp2,k)
  if v>bs:bs=v;bb=m
  if v>a:a=v
  if a>=b:break
 TT[key]=(d,bs,0 if bs>a0 and bs<b else 1 if bs>=b else 2,bb)
 return bs
def post(p,body):
 q=urllib.request.Request(U+p,data=json.dumps(body).encode(),headers={"content-type":"application/json"})
 try:
  with urllib.request.urlopen(q) as r:return json.load(r)
 except urllib.error.HTTPError as e:sys.exit(f"{p}: HTTP {e.code}")
def nm(i):return FL[F[i]]+str(R[i]+1)
def choose(pos,legal):
 f=pos.split()
 for i,ch in enumerate(f[0]):B[i]={'b':1,'B':2,'w':-1,'W':-2}.get(ch,0)
 S[0]=1 if f[1]=='b' else -1
 ncp=int(f[2])
 ix={nm(i):i for i in range(32)}
 mv=[tuple(ix[s[j:j+2]] for j in range(0,len(s),2)) for s in legal]
 if len(mv)==1:return legal[0]
 pc=sum(1 for x in B if x)
 LM[0]=12000 if pc>14 else 18000 if pc>10 else 30000
 if ncp>=39:
  cp=[m for m in mv if abs(R[m[1]]-R[m[0]])==2]
  if cp:mv=cp
 if len(TT)>150000:TT.clear()
 best=mv[0];ND[0]=0
 try:
  for d in range(1,13):
   mv.sort(key=lambda m:(m!=best,-len(m)))
   a=-10**9;bb=best
   for m in mv:
    p,cp2,k=do(m);S[0]=-S[0]
    v=-sr(d-1,-10**9,-a,1)
    S[0]=-S[0];un(m,p,cp2,k)
    if v>a:a=v;bb=m
   best=bb
   if a>90000:break
 except AB:pass
 return ''.join(nm(i) for i in best)
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  g=post("/move",{"game":g["game"],"move":choose(g["position"],g["legal_moves"])})
 print(f"game {g['game']}: {g['outcome']} by {g['reason']}",file=sys.stderr)
print(f"done: {g.get('wins')} won, {g.get('draws')} drawn, {g.get('losses')} lost",file=sys.stderr)
