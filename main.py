import json,os,sys,urllib.request,urllib.error
E=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("no env")
U=[[]for _ in range(32)];D=[[]for _ in range(32)];J=[[]for _ in range(32)];K=[[]for _ in range(32)]
for i in range(32):
 r=i//4;f=i%4*2+r%2
 for a,b in((1,1),(1,-1),(-1,1),(-1,-1)):
  r2=r+a;f2=f+b
  if 0<=r2<8 and 0<=f2<8:
   t=r2*4+(f2-r2%2)//2
   (U if a>0 else D)[i].append(t)
   r3=r+2*a;f3=f+2*b
   if 0<=r3<8 and 0<=f3<8:(J if a>0 else K)[i].append((r3*4+(f3-r3%2)//2,t))
A=[3,1,4,7,11,16,23,0];C=[0,1,2,3,3,2,1,0]
V=[[0]*32 for _ in range(5)]
for i in range(32):
 r=i//4;f=i%4*2+r%2
 V[3][i]=100+A[r]+C[f];V[4][i]=170+C[r]+C[f];V[1][i]=-(100+A[7-r]+C[f]);V[0][i]=-(170+C[7-r]+C[f])
def ev(b,s):
 t=0;n=0
 for i,p in enumerate(b):
  if p:t+=V[p+2][i];n+=1
 return s*(t+t*(24-n)//64)
def jp(b,s,i,p,c,fr,o):
 j=J[i]+K[i] if abs(p)==2 else J[i] if s>0 else K[i]
 f=0
 for l,v in j:
  if b[v]*s<0 and not b[l]:
   f=1;nb=b[:];nb[i]=0;nb[v]=0;nb[l]=p
   if abs(p)==1 and (l//4==7 if s>0 else l//4==0):o.append((fr,l,c+(v,),1))
   else:jp(nb,s,l,p,c+(v,),fr,o)
 if not f and c:o.append((fr,i,c,0))
def gn(b,s):
 o=[]
 for i,p in enumerate(b):
  if p*s>0:jp(b,s,i,p,(),i,o)
 if o:return o
 for i,p in enumerate(b):
  if p*s>0:
   q=U[i]+D[i] if abs(p)==2 else U[i] if s>0 else D[i]
   for t in q:
    if not b[t]:o.append((i,t,(),1 if abs(p)==1 and (t//4==7 if s>0 else t//4==0) else 0))
 return o
def ap(b,m):
 f,t,c,cr=m;p=b[f];nb=b[:];nb[f]=0
 for v in c:nb[v]=0
 nb[t]=p*2 if cr else p
 return nb
class B(Exception):pass
TT={};H=[0]*1024;N=0;LM=60000;DP=0
def S(b,s,d,a,be):
 global N
 N+=1
 if N>LM:raise B
 k=(tuple(b),s);e=TT.get(k);tm=None
 if e:
  if e[0]>=d:
   if e[1]==0:return e[2]
   if e[1]==1 and e[2]>=be:return e[2]
   if e[1]==-1 and e[2]<=a:return e[2]
  tm=e[3]
 if d<=0:return Q(b,s,a,be)
 ms=gn(b,s)
 if not ms:return -10000+DP-d
 ms.sort(key=lambda m:(1000000 if m==tm else 0)+(10000+sum(100 if abs(b[v])==1 else 170 for v in m[2]) if m[2] else 0)+(500 if m[3] else 0)+H[m[0]*32+m[1]],reverse=True)
 a0=a;bs=-99999;bm=None
 for m in ms:
  v=-S(ap(b,m),-s,d-1,-be,-a)
  if v>bs:bs=v;bm=m
  if v>a:a=v
  if a>=be:break
 fl=0
 if bs<=a0:fl=-1
 elif bs>=be:fl=1
 TT[k]=(d,fl,bs,bm)
 if a>=be and bm:H[bm[0]*32+bm[1]]+=d*d
 return bs
def Q(b,s,a,be):
 global N
 N+=1
 if N>LM:raise B
 st=ev(b,s)
 if st>=be:return be
 if st>a:a=st
 ms=gn(b,s)
 if not ms:return -10000
 if not ms[0][2]:return a
 ms.sort(key=lambda m:sum(100 if abs(b[v])==1 else 170 for v in m[2]),reverse=True)
 for m in ms:
  v=-Q(ap(b,m),-s,-be,-a)
  if v>a:a=v
  if a>=be:break
 return a
def ix(q):
 return (int(q[1])-1)*4+(ord(q[0])-97-(int(q[1])-1)%2)//2
def ch(b,s,lg):
 global N,DP
 rs=[]
 for mv in lg:
  sq=[mv[i:i+2] for i in range(0,len(mv),2)];p=[ix(x) for x in sq]
  c=tuple(ix(chr((ord(sq[j][0])+ord(sq[j+1][0]))//2)+str((int(sq[j][1])+int(sq[j+1][1]))//2)) for j in range(len(sq)-1) if abs(int(sq[j+1][1])-int(sq[j][1]))==2)
  cr=1 if abs(b[p[0]])==1 and (p[-1]//4==7 if s>0 else p[-1]//4==0) else 0
  rs.append(((p[0],p[-1],c,cr),mv))
 rs.sort(key=lambda x:sum(100 if abs(b[v])==1 else 170 for v in x[0][2]),reverse=True)
 bt=rs[0][1];N=0
 for d in range(1,13):
  DP=d
  try:
   a=-99999;sc={}
   for m,mv in rs:
    v=-S(ap(b,m),-s,d-1,-99999,-a)
    sc[mv]=v
    if v>a:a=v
   bb=max(rs,key=lambda x:sc[x[1]])
   bt=bb[1]
   if sc[bt]>9000:break
   rs.sort(key=lambda x:-sc[x[1]])
  except B:
   break
 return bt
MP={'.':0,'b':1,'B':2,'w':-1,'W':-2}
def po(p,bo):
 q=urllib.request.Request(E+p,data=json.dumps(bo).encode(),headers={"content-type":"application/json"})
 try:
  with urllib.request.urlopen(q) as r:return json.load(r)
 except urllib.error.HTTPError as e:sys.exit(f"{p} HTTP {e.code}")
while True:
 g=po("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  z=g["position"].split();b=[MP[c] for c in z[0]];s=1 if z[1]=="b" else -1
  g=po("/move",{"game":g["game"],"move":ch(b,s,g["legal_moves"])})
