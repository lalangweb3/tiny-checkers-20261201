import os,json,urllib.request as R
U=os.environ.get('MAKEFUN_ENV_URL','').rstrip('/')
def post(p,d):
 q=R.Request(U+p,data=json.dumps(d).encode(),headers={'Content-Type':'application/json'})
 return json.load(R.urlopen(q,timeout=30))
N=[];S=[]
for i in range(32):
 r=i>>2;f=(i&3)*2+(r&1);S.append('abcdefgh'[f]+str(r+1));t=[]
 for a,b in((1,-1),(1,1),(-1,-1),(-1,1)):
  x=r+a;y=f+b;t.append(x*4+y//2 if 0<=x<8 and 0<=y<8 else -1)
 N.append(tuple(t))
def parse(s):
 B=W=K=0
 for i,c in enumerate(s):
  if c!='.':
   m=1<<i
   if c in 'bB':B|=m
   else:W|=m
   if c.isupper():K|=m
 return B,W,K
def jp(B,W,K,s,i,ph,out,sc):
 E=W if s==0 else B;O=B|W;m=1<<i;f=0
 ds=range(4) if K&m else range(2) if s==0 else range(2,4)
 for d in ds:
  j=N[i][d]
  if j>=0 and E>>j&1:
   l=N[j][d]
   if l>=0 and not O>>l&1:
    f=1;n=1<<l;e=1<<j
    if s==0:b2=B^m^n;w2=W^e
    else:b2=B^e;w2=W^m^n
    k2=K&~m&~e
    if K&m:k2|=n
    v=sc+(140 if K&e else 100)
    if not K&m and (l>=28 if s==0 else l<4):out.append((ph+(l,),b2,w2,k2|n,v+50))
    else:jp(b2,w2,k2,s,l,ph+(l,),out,v)
 if not f and len(ph)>1:out.append((ph,B,W,K,sc))
def cap(B,W,K,s):
 P=B if s==0 else W;out=[];p=P
 while p:
  x=p&-p;p^=x;i=x.bit_length()-1;jp(B,W,K,s,i,(i,),out,0)
 return out
def gen(B,W,K,s):
 c=cap(B,W,K,s)
 if c:return c
 P=B if s==0 else W;O=B|W;out=[];p=P
 while p:
  x=p&-p;p^=x;i=x.bit_length()-1;m=x
  ds=range(4) if K&m else range(2) if s==0 else range(2,4)
  for d in ds:
   j=N[i][d]
   if j>=0 and not O>>j&1:
    n=1<<j
    if s==0:b2=B^m^n;w2=W
    else:b2=B;w2=W^m^n
    if K&m:k2=K^m^n;sc=0
    elif j>=28 if s==0 else j<4:k2=K|n;sc=50
    else:k2=K;sc=0
    out.append(((i,j),b2,w2,k2,sc))
 return out
def ev(B,W,K,s):
 v=0
 for M,g in((B,1),(W,-1)):
  p=M
  while p:
   x=p&-p;p^=x;i=x.bit_length()-1;r=i>>2;f=(i&3)*2+(r&1)
   if x&K:v+=g*140
   else:v+=g*(100+(r*4 if g>0 else (7-r)*4)+(3 if 2<=f<=5 else 0)+(2 if (g>0 and r==0) or (g<0 and r==7) else 0))
 return v+5 if s==0 else -v+5
TT={};H={};ND=0;BD=20000
class A(Exception):pass
def order(mv,s,tp):
 mv.sort(key=lambda m:-(m[4]+H.get((s,m[0][0],m[0][-1]),0)))
 if tp:
  for i,m in enumerate(mv):
   if m[0]==tp:mv.insert(0,mv.pop(i));break
def qs(B,W,K,s,a,b,nc):
 global ND;ND+=1
 if ND>BD:raise A
 g=gen(B,W,K,s)
 if not g:return -99990
 st=ev(B,W,K,s)+(0 if g[0][4]>99 else len(g))
 if st>=b:return b
 if st>a:a=st
 for ph,b2,w2,k2,sc in (m for m in g if m[4]>=50):
  v=-qs(b2,w2,k2,1-s,-b,-a,0)
  if v>=b:return b
  if v>a:a=v
 return a
def sr(B,W,K,s,d,a,b,pl,nc):
 global ND;ND+=1
 if ND>BD:raise A
 if nc>=40:return max(0,ev(B,W,K,s))
 mv=gen(B,W,K,s)
 if not mv:return -99990+pl
 if d<=0:return qs(B,W,K,s,a,b,nc)
 k=(B,W,K,s,nc);e=TT.get(k);tp=None
 if e:
  tp=e[3]
  if e[0]>=d:
   if e[2]==0:return e[1]
   if e[2]==1 and e[1]>=b:return e[1]
   if e[2]==2 and e[1]<=a:return e[1]
 order(mv,s,tp);ao=a;bv=-10**9;bo=None
 for ph,b2,w2,k2,sc in mv:
  v=-sr(b2,w2,k2,1-s,d-1,-b,-a,pl+1,0 if sc>99 else nc+1)
  if v>bv:bv=v;bo=ph
  if v>a:a=v
  if a>=b:
   H[(s,ph[0],ph[-1])]=H.get((s,ph[0],ph[-1]),0)+d*d
   break
 TT[k]=(d,bv,0 if ao<bv<b else 1 if bv>=b else 2,bo)
 return bv
def rt(B,W,K,s,nc):
 global ND
 mv=gen(B,W,K,s)
 if not mv:return None
 if len(mv)==1:return mv[0]
 bm=mv[0];ND=0
 if len(TT)>250000:TT.clear()
 for d in range(1,25):
  try:
   e=TT.get((B,W,K,s,nc));order(mv,s,e[3] if e else None)
   a=-10**9;bb=None
   for ph,b2,w2,k2,sc in mv:
    v=-sr(b2,w2,k2,1-s,d-1,-10**9,-a,1,0 if sc>99 else nc+1)
    if v>a:a=v;bb=ph
   if bb:bm=[m for m in mv if m[0]==bb][0]
  except A:break
 return bm
def main():
 while True:
  g=post('/game',{})
  if g.get('status')=='done':return
  while g.get('status')=='your_move':
   p=g['position'].split();B,W,K=parse(p[0])
   s=(0 if p[1]=='b' else 1) if len(p)>1 else (0 if g.get('colour')=='b' else 1)
   nc=int(p[2]) if len(p)>2 else 0
   lm=g.get('legal_moves') or []
   m=rt(B,W,K,s,nc)
   ms=''.join(S[i] for i in m[0]) if m else ''
   if not ms or (lm and ms not in lm):ms=lm[0] if lm else ''
   if not ms:return
   g=post('/move',{'game':g['game'],'move':ms})
main()
