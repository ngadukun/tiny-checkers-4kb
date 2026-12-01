import os,json,http.client
def q(r,f):
 return r*4+(f-(r&1))//2 if 0<=r<8 and 0<=f<8 and not(r+f)%2 else-1
R=[(i//4,2*(i%4)+((i//4)&1))for i in range(32)]
N=[chr(97+f)+str(r+1)for r,f in R]
I={n:i for i,n in enumerate(N)}
J=[];S=[]
for i in range(32):
 r,f=R[i];a=[];b=[]
 for d in(1,-1):
  for e in(1,-1):
   m=q(r+d,f+e)
   if m>=0:
    b.append((m,d));l=q(r+2*d,f+2*e)
    if l>=0:a.append((m,l,d))
 J.append(a);S.append(b)
V=[0]*32;W=[0]*32;K=[0]*32
for i in range(32):
 r,f=R[i];c=int(3-abs(f-3.5))
 V[i]=100+7*r+c+(6 if r==0 else 0)
 W[i]=100+7*(7-r)+c+(6 if r==7 else 0)
 K[i]=172+c*2
def E(b):
 s=n=0
 for i,p in enumerate(b):
  if p:n+=1;s+=V[i] if p==1 else K[i] if p==2 else-W[i] if p==-1 else-K[i]
 return s*(172-3*n)//100
def jp(b,i,p,s,pa,ca,re):
 w=1-2*s;g=abs(p)==2;f=0
 for m,l,d in J[i]:
  if g or d==w:
   v=b[m]
   if v and(v>0)!=(s==0)and not b[l]:
    f=1;b[i]=0;b[l]=p;b[m]=0
    if(not g)and R[l][0]==7-7*s:re.append((tuple(pa+[l]),tuple(ca+[m])))
    else:jp(b,l,p,s,pa+[l],ca+[m],re)
    b[i]=p;b[l]=0;b[m]=v
 if not f and len(pa)>1:re.append((tuple(pa),tuple(ca)))
def gc(b,s):
 re=[]
 for i,p in enumerate(b):
  if p and(p>0)==(s==0):jp(b,i,p,s,[i],[],re)
 return re
def gn(b,s):
 c=gc(b,s)
 return c or[((i,l),())for i,p in enumerate(b)if p and(p>0)==(s==0)for l,d in S[i]if(abs(p)==2 or d==1-2*s)and not b[l]]
T={};KL=[[0,0]for _ in range(64)];H=[[0]*32 for _ in range(32)];ND=[0];BG=[45000];MC=[0]
class A(Exception):pass
def ap(b,m):
 pa,ca=m;p=b[pa[0]];sv=[b[c]for c in ca];b[pa[0]]=0
 for c in ca:b[c]=0
 cr=abs(p)==1 and R[pa[-1]][0]==7*(p>0)
 b[pa[-1]]=(2 if p>0 else-2)if cr else p
 return p,sv
def un(b,m,p,sv):
 pa,ca=m;b[pa[0]]=p;b[pa[-1]]=0
 for c,v in zip(ca,sv):b[c]=v
def od(b,ms,pl):
 def k(m):
  pa,ca=m
  if ca:
   s=10000+100*len(ca)
   for c in ca:s+=abs(b[c])
   return-s
  if m in KL[pl]:return-5000
  return-(H[pa[0]][pa[-1]]//16)
 ms.sort(key=k);return ms
def qs(b,s,a,be,nc):
 ND[0]+=1
 if ND[0]>BG[0]:raise A()
 if nc>=40:return 0
 c=gc(b,s)
 if not c:
  v=E(b);return v if s==0 else-v
 bv=-10**9
 for m in od(b,c,0):
  p,sv=ap(b,m)
  try:v=-qs(b,1-s,-be,-a,0)
  finally:un(b,m,p,sv)
  if v>bv:bv=v
  if v>a:a=v
  if a>=be:break
 return bv
def sr(b,s,d,a,be,pl,nc):
 ND[0]+=1
 if ND[0]>BG[0]:raise A()
 if nc>=40:return 0
 if d<=0:return qs(b,s,a,be,nc)
 k=(tuple(b),s);e=T.get(k)
 if e and e[0]>=d:
  _,v,f=e
  if f==0:return v
  if f==1 and v>a:a=v
  elif f==2 and v<be:be=v
  if a>=be:return v
 ms=gn(b,s)
 if not ms:return-100000+pl
 a0=a;bv=-10**9
 for m in od(b,ms,pl):
  p,sv=ap(b,m)
  try:v=-sr(b,1-s,d-1,-be,-a,pl+1,0 if m[1]else nc+1)
  finally:un(b,m,p,sv)
  if v>bv:bv=v
  if v>a:a=v
  if a>=be:
   if not m[1]:
    if KL[pl][0]!=m:KL[pl][1]=KL[pl][0];KL[pl][0]=m
    H[m[0][0]][m[0][-1]]+=d*d
   break
 if len(T)>99999:T.clear()
 T[k]=(d,bv,2 if bv<=a0 else 1 if bv>=be else 0)
 return bv
def rt(b,s,nc,ms):
 if len(ms)==1:return ms[0]
 MC[0]+=1;BG[0]=45000 if MC[0]<300 else 30000 if MC[0]<700 else 18000
 ND[0]=0;bt=ms[0]
 try:
  for d in(2,4,6,8,10,12):
   a=cb=-10**9;cu=0
   for m in od(b,list(ms),0):
    p,sv=ap(b,m)
    try:v=-sr(b,1-s,d-1,-10**9,-a,1,0 if m[1]else nc+1)
    finally:un(b,m,p,sv)
    if v>cb:cb=v;cu=m
    if v>a:a=v
   bt=cu
 except A:pass
 return bt
def ps(t):
 x,stm,nc=t.split();b=[0]*32
 for i,ch in enumerate(x):b[i]={'b':1,'B':2,'w':-1,'W':-2}.get(ch,0)
 return b,0 if stm=='b' else 1,int(nc)
def pm(m):
 pa=tuple(I[m[i:i+2]]for i in range(0,len(m),2));ca=[]
 for x,y in zip(pa,pa[1:]):
  ra,fa=R[x];rb,fb=R[y];ca.append(q((ra+rb)//2,(fa+fb)//2))
 return(pa,tuple(ca))
def main():
 u=os.environ['MAKEFUN_ENV_URL'][7:];h=u.partition('/')[0]
 c=http.client.HTTPConnection(h,timeout=30)
 def po(a,o):
  c.request('POST',a,json.dumps(o),{'Content-Type':'application/json'})
  return json.loads(c.getresponse().read())
 while 1:
  g=po('/game',{})
  if g.get('status')=='done':break
  while g.get('status')=='your_move':
   b,s,nc=ps(g['position']);ms=[pm(m)for m in g['legal_moves']]
   mv=rt(b,s,nc,ms)
   g=po('/move',{'game':g['game'],'move':''.join(N[x]for x in mv[0])})
main()
