import json,os,sys,urllib.request as u
U=os.environ.get("MAKEFUN_ENV_URL") or ""
RK=[i//4 for i in range(32)];FL=[i%4*2+i//4%2 for i in range(32)]
NM=[chr(97+FL[i])+str(RK[i]+1) for i in range(32)]
DR=(1,1,-1,-1);DF=(-1,1,-1,1)
def tb(k):
 return [((RK[s]+DR[d]*k)*4+(FL[s]+DF[d]*k)//2 if 0<=RK[s]+DR[d]*k<8 and 0<=FL[s]+DF[d]*k<8 else -1) for s in range(32) for d in range(4)]
ST=tb(1);JM=tb(2)
PM=[0]*32;PK=[0]*32
for s in range(32):
 r=RK[s];f=FL[s]
 PM[s]=(0,0,2,4,7,11,16,0)[r]+(3 if 2<=r<=5 and 2<=f<=5 else 0)+(8 if r==0 and f in(2,6) else 4 if r==0 and f==4 else 0)-(1 if f in(0,7) else 0)
 PK[s]=3*(min(f,7-f)+min(r,7-r))-6
M=100000;LIM=15000
N=[0];TT={};HS={};GP=0
D=Exception
def ev(B,s):
 m=p=n=0
 for x,v,t in((B[0],100,PM),(B[1],130,PK),(B[2],-100,PM),(B[3],-130,PK)):
  while x:
   b=x&-x;q=b.bit_length()-1;x^=b;m+=v;p+=t[q] if v>0 else -t[31-q];n+=1
 return (m+p+m*(24-n)//96)*(1 if s==0 else -1)
def gen(B,s):
 us=B[0]|B[1] if not s else B[2]|B[3]
 th=B[2]|B[3] if not s else B[0]|B[1]
 kg=B[1]|B[3];oc=us|th;out=[];qm=[]
 def jp(a,k,oc,th,cp,st,pa):
  g=0;o=0 if k or not s else 2
  for d in range(4 if k else 2):
   dd=d+o;md=ST[a*4+dd];ld=JM[a*4+dd]
   if ld<0 or oc>>ld&1:continue
   if md<0 or not th>>md&1:continue
   g=1;nc=cp|1<<md;pa.append(ld)
   if not k and (ld>=28 if not s else ld<4):out.append((st,ld,nc,tuple(pa)))
   else:jp(ld,k,oc&~(1<<md),th&~(1<<md),nc,st,pa)
   pa.pop()
  if not g and cp:out.append((st,a,cp,tuple(pa)))
 x=us
 while x:
  b=x&-x;a=b.bit_length()-1;x^=b
  jp(a,kg>>a&1,oc&~(1<<a),th,0,a,[a])
 if out:return out
 x=us
 while x:
  b=x&-x;a=b.bit_length()-1;x^=b
  k=kg>>a&1;o=0 if k or not s else 2
  for d in range(o,o+(4 if k else 2)):
   t=ST[a*4+d]
   if t>=0 and not oc>>t&1:qm.append((a,t,0,(a,t)))
 return qm
def ap(B,s,f,t,c,q):
 B=B[:];u=s*2;e=2-u
 B[e]&=~c;B[e+1]&=~c;k=B[u+1]>>f&1
 B[u]&=~(1<<f);B[u+1]&=~(1<<f)
 B[u+((k or t>=28) if not s else (k or t<4))]|=1<<t
 return B,0 if c else q+1
def neg(B,s,q,ply,d,a,b):
 N[0]+=1
 if N[0]>=LIM:raise D
 if q>=40 or GP+ply>=400:return 0
 ms=gen(B,s)
 if not ms:return -M+ply
 kg=B[1]|B[3];tm=None;a0=a
 if d<=0:
  st=ev(B,s)
  if st>=b:return b
  if st>a:a=st
  if ply>48:return a
  ms=[m for m in ms if m[2]]
  if not ms:return a
 else:
  key=(*B,s,q)
  e=TT.get(key)
  if e and e[0]>=d:
   if e[1]==1 or e[1]==2 and e[2]>=b or e[1]==3 and e[2]<=a:return e[2]
   tm=e[3]
 if len(ms)>1:ms.sort(key=lambda m:(m==tm,m[2].bit_count(),HS.get((s,m[0],m[1]),0)),reverse=True)
 best=-M-1;bv=None
 for i,m in enumerate(ms):
  nb,nq=ap(B,s,m[0],m[1],m[2],q)
  r=d-1
  if d>=3 and i>=3 and not m[2]:r=d-2
  sc=-neg(nb,1-s,nq,ply+1,r,-b,-a)
  if r<d-1 and sc>a:sc=-neg(nb,1-s,nq,ply+1,d-1,-b,-a)
  if sc>best:best=sc;bv=m
  if sc>a:a=sc
  if a>=b:
   if d>0 and not m[2]:HS[(s,m[0],m[1])]=HS.get((s,m[0],m[1]),0)+d*d
   break
 if d>0:
  if len(TT)>250000:TT.clear()
  TT[key]=(d,2 if best>=b else 3 if best<=a0 else 1,best,bv)
 return best
def txt(m):return "".join(NM[x] for x in m[3])
def choose(pos,legal,gp):
 global GP;GP=gp
 b,sw,q=pos.split();s=sw=="w";q=int(q)
 B=[0,0,0,0]
 for i,ch in enumerate(b):
  if ch!=".":B["bBwW".index(ch)]|=1<<i
 ms=gen(B,s)
 if not ms:return legal[0]
 if len(ms)==1:return txt(ms[0])
 sc={};best=ms[0];N[0]=0;d=1
 try:
  while d<64:
   a=-M-1
   for m in ms:
    nb,nq=ap(B,s,m[0],m[1],m[2],q)
    sc[m]=-neg(nb,1-s,nq,1,d-1,-M-1,-a)
    if sc[m]>a:a=sc[m]
   ms.sort(key=lambda m:-sc[m])
   best=ms[0]
   d+=1
 except D:pass
 t=txt(best)
 return t if t in legal else legal[0]
def post(p,y):
 r=u.Request(U+p,data=json.dumps(y).encode())
 try:
  with u.urlopen(r) as z:return json.load(z)
 except Exception as e:sys.exit(e)
def main():
 if not U:sys.exit(1)
 while True:
  g=post("/game",{})
  if g["status"]=="done":break
  while g["status"]=="your_move":
   g=post("/move",{"game":g["game"],"move":choose(g["position"],g["legal_moves"],g["plies"])})
  print(g["game"],g["outcome"],file=sys.stderr)
 print("done:",g.get("wins"),g.get("draws"),g.get("losses"),file=sys.stderr)
if __name__=="__main__":main()
