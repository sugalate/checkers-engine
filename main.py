import os,sys,json,urllib.request
# Checkers engine.
NM=[];ST=[];JP=[];MT=[];KT=[];SQ=[]
for i in range(32):
 r,f=i//4,2*(i%4)+(i//4&1)
 NM.append(chr(97+f)+str(r+1));SQ.append((7-r)*8+f);su=[];sd=[];ju=[];jd=[]
 for dr,L,J in((1,su,ju),(-1,sd,jd)):
  if 0<=r+dr<8:
   for df in(-1,1):
    if 0<=f+df<8:
     j=(r+dr)*4+(f+df-((r+dr)&1))//2;L.append(j)
     if 0<=r+2*dr<8 and 0<=f+2*df<8:J.append((j,(r+2*dr)*4+(f+2*df-((r+2*dr)&1))//2))
 ST.append((su,sd));JP.append((ju,jd));c=8 if 2<=r<=5 and 2<=f<=5 else 0
 MT.append(100+6*r+c+5*(not r)-3*(f%7==0));KT.append(210)
def ev32(B,W,BK,WK,s):
 t=0
 for bits,sg,KB,mg in((B,1,BK,0),(W,-1,WK,1)):
  x=bits
  while x:
   b=x&-x;i=b.bit_length()-1;j=i^28 if mg else i
   t+=sg*(KT[j]if KB>>i&1 else MT[j]);x^=b
 return s*t
def dfs(M,E,MK,EK,s,pos,king,path,out):
 for mid,land in JP[pos][s<0]+(JP[pos][1-(s<0)]if king else[]):
  if E>>mid&1 and not(M|E)>>land&1:
   nm=M&~(1<<pos)|1<<land;ne=E&~(1<<mid);nek=EK&ne;cr=land<4 or land>27;p2=path+(land,)
   nmk=MK^(1<<pos|1<<land)if king else MK|1<<land if cr else MK
   st=((ne,nm,nek,nmk)if s<0 else(nm,ne,nmk,nek))+(p2,)
   if cr and not king:out.append(st)
   else:
    m=len(out);dfs(nm,ne,nmk,nek,s,land,king,p2,out)
    if len(out)==m:out.append(st)
def gen(B,W,BK,WK,s):
 M,E,MK,EK=(B,W,BK,WK)if s>0 else(W,B,WK,BK)
 raw=[];x=M
 while x:
  b=x&-x;i=b.bit_length()-1;x^=b
  dfs(M,E,MK,EK,s,i,bool(MK>>i&1),(i,),raw)
 if not raw:
  occ=M|E;x=M
  while x:
   b=x&-x;i=b.bit_length()-1;x^=b;king=MK>>i&1
   for u2 in((0,1)if king else(s<0,)):
    for j in ST[i][u2]:
     if not occ>>j&1:
      nmk=MK^(1<<i|1<<j)if king else MK|(1<<j)*(j<4 or j>27)
      nm=M&~(1<<i)|1<<j
      raw.append(((E,nm,EK,nmk)if s<0 else(nm,E,nmk,EK))+((i,j),))
 return[a+((B|W).bit_count()-(a[0]|a[1]).bit_count(),)for a in raw]
TT={};ND=[0];BUD=40000
def search(B,W,BK,WK,s,d,a,be,root=None):
 ND[0]+=1
 if ND[0]>BUD:return ev32(B,W,BK,WK,s)
 ms=gen(B,W,BK,WK,s)
 if not ms:return-9999-d
 if d<=0:
  if ms[0][5]:d=1
  else:return ev32(B,W,BK,WK,s)
 k=(B,W,BK,WK,s,d)
 if root is None and k in TT:return TT[k]
 a0=a;best=-10**9
 ms.sort(key=lambda m:-m[5])
 for nb,nw,nbk,nwk,path,nc in ms:
  v=-search(nb,nw,nbk,nwk,-s,d-1,-be,-a)
  if v>best:
   best=v
   if root is not None:root[0]=(path,(nb,nw,nbk,nwk))
  if best>a:a=best
  if a>=be:break
 if a0<best<be and abs(best)<9000:TT[k]=best
 return best
def pick(B,W,BK,WK,s):
 ms=gen(B,W,BK,WK,s)
 if not ms:return None,None
 n=(B|W).bit_count();d=6+(n<=14)*2+(n<=8)*2
 TT.clear();ND[0]=0;root=[None]
 search(B,W,BK,WK,s,d,-10**9,10**9,root)
 return''.join(NM[i]for i in root[0][0]),root[0][1]
def cvt(x,inv):
 B=W=BK=WK=0;b=[0]*64
 for i in range(32):
  if inv:b[SQ[i]]=(2 if x[2]>>i&1 else 1)if x[0]>>i&1 else(-2 if x[3]>>i&1 else-1)if x[1]>>i&1 else 0
  else:
   v=x[SQ[i]];z=1<<i
   if v:B|=z*(v>0);W|=z*(v<0);BK|=z*(v==2);WK|=z*(v==-2)
 return b if inv else(B,W,BK,WK)
def moves(b,s):
 B,W,BK,WK=cvt(b,0)
 return[(cvt(m[:4],1),''.join(NM[i]for i in m[4]),m[5])for m in gen(B,W,BK,WK,s)]
def ev(b,s):return ev32(*cvt(b,0),s)
def best_move(b,s):
 mv,st=pick(*cvt(b,0),s)
 return(mv,cvt(st,1))if mv else(None,None)
def start():return cvt((4095,4095<<20,0,0),1)
def stdio(D={'.':0,'r':1,'R':2,'b':-1,'B':-2}):
 for line in sys.stdin:
  t=line.split()
  if len(t)>1:
   mv,_=best_move([D[x]for x in t[0][:64]],1 if t[1]=='r'else-1)
   print(mv or'',flush=True)
def env_loop():
 U=os.getenv('MAKEFUN_ENV_URL').rstrip('/')
 def post(p,b):
  with urllib.request.urlopen(U+p,json.dumps(b).encode())as r:return json.load(r)
 while True:
  g=post('/game',{})
  if g['status']=='done':return
  while g['status']=='your_move':
   t=g['position'].split();Q=[0,0,0,0]
   for i,ch in enumerate(t[0]):
    if ch!='.':
     w=ch in'wW';Q[w]|=1<<i;Q[2+w]|=(1<<i)*(ch<'a')
   mv,_=pick(*Q,1 if t[1]=='b'else-1)
   try:g=post('/move',{'game':g['game'],'move':mv})
   except:
    g=post('/game',{})
    if g['status']=='your_move':
     g=post('/move',{'game':g['game'],'move':g['legal_moves'][0]})
if __name__=='__main__':env_loop()if os.getenv('MAKEFUN_ENV_URL')else stdio()
