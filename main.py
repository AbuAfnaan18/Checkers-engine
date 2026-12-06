import json as J,os,sys,urllib.request as W
U=os.environ.get("MAKEFUN_ENV_URL") or sys.exit()
A=["abcdefgh"[(s&3)*2+(s>>2&1)]+str(s//4+1) for s in range(32)]
S=[[-1]*4 for _ in range(32)];J_=[[-1]*4 for _ in range(32)]
for s in range(32):
 r,f=s>>2,(s&3)*2+(s>>2&1)
 for d,(a,b) in enumerate(((1,-1),(1,1),(-1,-1),(-1,1))):
  x,y=r+a,f+b
  if 0<=x<8 and 0<=y<8:
   S[s][d]=x*4+y//2;x+=a;y+=b
   if 0<=x<8 and 0<=y<8:J_[s][d]=x*4+y//2
Y=[0,0,2,4,7,11,16,0]
E=[sum(1<<S[s][d] for d in range(4) if S[s][d]>=0) for s in range(32)]
R=[];D=[]
for s in range(32):
 r,f=s>>2,(s&3)*2+(s>>2&1)
 m=Y[r]+(3 if 2<=r<=5 and 2<=f<=5 else 0)-(f==0 or f==7)
 if r==0:m+=8 if f in(2,6) else 4 if f==4 else 0
 R.append(m);D.append(3*(min(f,7-f)+min(r,7-r))-6)
def G(b,w,k,s):
 u=b if s==0 else w;t=w if s==0 else b;o=b|w;M=[];W_=[]
 def j(q,p,g,o,t,c,a):
  y=0
  for d in range(4) if g else ((0,1) if s==0 else (2,3)):
   l=J_[q][d]
   if l<0 or o>>l&1:continue
   n=S[q][d]
   if not t>>n&1:continue
   y=1;z=c|1<<n;h=a+(l,)
   if not g and (l>=28 if s==0 else l<4):M.append((p,l,z,1,h))
   else:j(l,p,g,o^1<<n,t^1<<n,z,h)
  if not y and c:M.append((p,q,c,0,a))
 m=u
 while m:
  x=m&-m;q=x.bit_length()-1;m^=x;g=k>>q&1
  if t&E[q]:j(q,q,g,o^x,t,0,(q,))
  for d in range(4) if g else ((0,1) if s==0 else (2,3)):
   y=S[q][d]
   if y>=0 and not o>>y&1:W_.append((q,y,0,not g and (y>=28 if s==0 else y<4),(q,y)))
 if M:return M,1
 return W_,0
def V(b,w,k,s):
 v=p=0;m=b
 while m:
  x=m&-m;q=x.bit_length()-1;m^=x
  if k>>q&1:v+=150;p+=D[q]
  else:v+=100;p+=R[q]
 m=w
 while m:
  x=m&-m;q=x.bit_length()-1;m^=x
  if k>>q&1:v-=150;p-=D[31-q]
  else:v-=100;p-=R[31-q]
 v+=v*(24-(b|w).bit_count())//96
 return v+p if s==0 else -v-p
def K(b,w,k,s,v):
 f,t,c,r,_=v;x=1<<f;y=1<<t;g=k>>f&1;z=k&~c
 if s==0:b=(b&~x)|y;w&=~c
 else:w=(w&~x)|y;b&=~c
 if g:z=(z&~x)|y
 elif r:z|=y
 return b,w,z
T={};L=[-1]*130;H=[0]*2048;C=0;B=0;Z=0;M=100000;N=10000
def S_(b,w,k,s,d,a,e,p,q,g):
 global C,B
 C+=1
 if Z and C>=Z:B=1;return 0
 if q>=40 or g>=400:return 0
 v,c=G(b,w,k,s)
 if not v:return -M+p
 if d<=0 and not c or p>=128:return V(b,w,k,s)
 y=(b,w,k,s,q,g);t=T.get(y);o=None
 if t:
  u=t[1]-p if t[1]>M-200 else t[1]+p if t[1]<-M+200 else t[1]
  if t[0]>=d and (t[2]==0 or t[2]==1 and u>=e or t[2]==2 and u<=a):return u
  o=t[3]
 def f(m):
  if o and m[:3]==o[:3]:return 1<<30
  a_,b_,c_,d_,_=m
  if c_:return 1000000+c_.bit_count()*1000+(c_&k).bit_count()*500+(d_ and 100)
  if d_:return 500000
  n=a_*32+b_
  if L[p]==n:return 300000
  return H[s*1024+n]
 v.sort(key=f,reverse=True)
 h=-M-1;n=v[0];a0=a
 for m in v:
  a_,b_,c_,d_,_=m
  z=-S_(*K(b,w,k,s,m),s^1,d-1,-e,-a,p+1,0 if c_ else q+1,g+1)
  if B:return 0
  if z>h:h=z;n=m
  if z>a:a=z
  if a>=e:
   if not c_ and not d_:
    n_=a_*32+b_;L[p]=n_
    H[s*1024+n_]+=d*d+1
   break
 z=h+p if h>M-200 else h-p if h<-M+200 else h
 T[y]=(d,z,2 if h<=a0 else 1 if h>=e else 0,n)
 return h
def O(b,w,k,s,q,g):
 global C,B,Z
 v,_=G(b,w,k,s)
 if len(v)==1:return v[0]
 o=list(v);h=o[0];C=0
 for d in range(1,65):
  Z=0 if d==1 else N;B=0;a=-M-1;u=[]
  for m in o:
   t=-S_(*K(b,w,k,s,m),s^1,d-1,-M-1,-a,1,0 if m[2] else q+1,g+1)
   if B:break
   u.append((t,m))
   if t>a:a=t
  if B:break
  u.sort(key=lambda t:-t[0]);h=u[0][1];o=[m for _,m in u]
  if u[0][0]>=M-200:break
 return h
def P(p):
 t,d,q=p.split();b=w=k=0
 for i,c in enumerate(t):
  if c!='.':
   x=1<<i
   if c in 'bB':b|=x
   else:w|=x
   if c.isupper():k|=x
 return b,w,k,0 if d=='b' else 1,int(q)
def Q(p,y):
 try:
  with W.urlopen(W.Request(U+p,data=J.dumps(y).encode())) as r:return J.load(r)
 except Exception:sys.exit()
def X(p,l,g):
 b,w,k,s,q=P(p);v,_=G(b,w,k,s)
 if {''.join(A[x] for x in m[4]) for m in v}!=set(l):
  return min(l,key=lambda m:-(len(m)//2-1 if abs(int(m[3])-int(m[1]))==2 else 0))
 m=O(b,w,k,s,q,g)
 return ''.join(A[x] for x in m[4])
while 1:
 g=Q("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  g=Q("/move",{"game":g["game"],"move":X(g["position"],g["legal_moves"],g["plies"])})
print(g.get('wins'),g.get('draws'),g.get('losses'),file=sys.stderr)
