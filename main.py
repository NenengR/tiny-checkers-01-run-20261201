import json as j,os as o,sys as y,urllib.request as u
U=o.environ["MAKEFUN_ENV_URL"]
S=[-1]*128;J=[-1]*128;D=((0,1),(2,3),(0,1,2,3))
A=[0,0,2,4,7,11,16,0];P=[0]*32;Q=[0]*32
for q in range(32):
 r=q>>2;f=(q&3)*2+(r&1);P[q]=A[r]+3*(2<=r<6 and 2<=f<6)-(f%7==0)+(r==0)*[0,0,8,0,4,0,8,0][f];Q[q]=3*(min(f,7-f)+min(r,7-r))-6
 for d,(a,b) in enumerate(((1,-1),(1,1),(-1,-1),(-1,1))):
  x=r+a;z=f+b
  if 0<=x<8 and 0<=z<8:S[q*4+d]=x*4+(z>>1)
  x+=a;z+=b
  if 0<=x<8 and 0<=z<8:J[q*4+d]=x*4+(z>>1)
M=100000;N=14000;C=[0];T={};KL=[[0,0] for _ in range(256)]
class X(Exception):pass
def jp(b,w,q,g,c,fr,R,s,dr):
 n=0;E=w if s==0 else b
 for d in dr:
  l=J[q*4+d];m=S[q*4+d]
  if l>=0 and not (b|w)>>l&1 and (E>>m)&1:
   n=1;z=c|1<<m
   if not g and l>>2==(7 if s==0 else 0):R.append(fr|l<<5|z<<10|1<<42)
   else:jp(b&~(1<<m),w&~(1<<m),l,g,z,fr,R,s,dr)
 if not n and c:R.append(fr|q<<5|c<<10)
def gn(B,W,K,s):
 R=[];V=B if s==0 else W;v=V
 while v:
  t=v&-v;v^=t;q=t.bit_length()-1;g=(K>>q)&1;jp(B&~t,W&~t,q,g,0,q,R,s,D[2 if g else s])
 if R:return R
 v=V
 while v:
  t=v&-v;v^=t;q=t.bit_length()-1;g=(K>>q)&1
  for d in D[2 if g else s]:
   x=S[q*4+d]
   if x>=0 and not (B|W)>>x&1:R.append(q|x<<5|(1<<42 if not g and x>>2==(7 if s==0 else 0) else 0))
 return R
def ap(B,W,K,s,m):
 f=m&31;t=(m>>5)&31;c=(m>>10)&4294967295;F=1<<f;T=1<<t;O=[B,W];O[s]&=~F;O[s]|=T;O[1-s]&=~c;K&=~c
 if m>>42:K|=T
 elif (K>>f)&1:K&=~F;K|=T
 return O[0],O[1],K
def ev(B,W,K,s,mv):
 a=b=c=d=0
 for q in range(32):
  t=1<<q
  if B&t:
   k=(K>>q)&1;v=100+50*k;a+=v+(Q[q] if k else P[q]);c+=v
  elif W&t:
   k=(K>>q)&1;v=100+50*k;b+=v+(Q[31-q] if k else P[31-q]);d+=v
 n=(B|W).bit_count();m=c-d
 if s:a,b=b,a;m=-m
 return a-b+m*(24-n)//96+2*len(mv)
def sr(B,W,K,s,q,pl,dp,al,be,rp):
 C[0]+=1
 if C[0]>N:raise X
 if q>=40 or rp+pl>=400:return 0
 ky=(B,W,K,s,q);te=T.get(ky);tm=te[3] if te else 0
 if te and te[0]>=dp and (te[2]==0 or te[2]==1 and te[1]>=be or te[2]==2 and te[1]<=al):return te[1]
 mv=gn(B,W,K,s)
 if not mv:return -M+pl
 if dp<=0:
  cp=[m for m in mv if m>>10]
  if not cp:return ev(B,W,K,s,mv)
  ms=cp
 else:ms=mv
 def kz(m):
  c=(m>>10)&4294967295
  return (1000+10*c.bit_count()+3*(c&K!=0)+5*(m>>42) if c else 0)+60*(m==KL[pl][0])+50*(m==KL[pl][1])+100000*(m==tm)
 ms.sort(key=kz,reverse=True);bs=-M;bm=0;ao=al
 for m in ms:
  B2,W2,K2=ap(B,W,K,s,m);sc=-sr(B2,W2,K2,1-s,(q+1)*(m>>10==0),pl+1,dp-1,-be,-al,rp)
  if sc>bs:bs=sc;bm=m
  if sc>al:al=sc
  if al>=be:
   if not m>>10 and KL[pl][0]!=m:KL[pl][1]=KL[pl][0];KL[pl][0]=m
   break
 T[ky]=(dp,bs,1 if bs>=be else 2 if bs<=ao else 0,bm)
 return bs
def rt(B,W,K,s,q,rp):
 mv=gn(B,W,K,s)
 if len(mv)<2:return mv[0]
 C[0]=0;bs=mv[0]
 for d in range(1,33):
  try:
   al=-M;be=M;nb=bs;ns=-M
   for m in mv:
    B2,W2,K2=ap(B,W,K,s,m);sc=-sr(B2,W2,K2,1-s,(q+1)*(m>>10==0),1,d-1,-be,-al,rp)
    if sc>ns:ns=sc;nb=m
    if sc>al:al=sc
  except X:break
  bs=nb
  if ns>=M-200:break
 return bs
def nm(q):return chr(97+(q&3)*2+((q>>2)&1))+str((q>>2)+1)
def ph(B,W,K,s,m):
 f=m&31;t=(m>>5)&31;c=(m>>10)&4294967295
 if not c:return nm(f)+nm(t)
 g=(K>>f)&1;oc=(B|W)&~c&~(1<<f);o=[f];cur=f
 while c:
  fd=0
  for d in D[2 if g else s]:
   md=S[cur*4+d];ld=J[cur*4+d]
   if ld>=0 and (c>>md)&1 and not (oc>>ld)&1:o.append(ld);c&=~(1<<md);cur=ld;fd=1;break
  if not fd:break
 return "".join(nm(x) for x in o)
def ps(p):
 a,b,c=p.split();B=W=K=0
 for i,ch in enumerate(a):
  if ch in "bB":B|=1<<i
  elif ch in "wW":W|=1<<i
  if ch.isupper():K|=1<<i
 return B,W,K,0 if b=="b" else 1,int(c)
def pt(p,b):
 try:
  with u.urlopen(u.Request(U+p,data=j.dumps(b).encode())) as x:return j.load(x)
 except Exception as z:y.exit(z)
while True:
 g=pt("/game",{})
 if g["status"][0]=="d":break
 while g["status"][0]=="y":
  B,W,K,s,q=ps(g["position"]);mv=gn(B,W,K,s);mn={ph(B,W,K,s,m) for m in mv};L=g["legal_moves"]
  if mn!=set(L):print("MM",g["game"],file=y.stderr)
  t=ph(B,W,K,s,rt(B,W,K,s,q,g["plies"])) if mv else L[0]
  if t not in L:t=L[0]
  g=pt("/move",{"game":g["game"],"move":t})
print(g.get("wins"),g.get("draws"),g.get("losses"),file=y.stderr)
