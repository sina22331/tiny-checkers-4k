import json,os,urllib.request
B=[1<<i for i in range(32)]
F='abcdefgh'
N=[F[c*2+(r&1)]+str(r+1)for r in range(8)for c in range(4)]
S=[-1]*128;P=[0]*32;G=[0]*32;V=[0,0,2,4,7,11,16,0];D=((1,-1),(1,1),(-1,-1),(-1,1))
for q in range(32):
 r=q>>2;f=(q&3)*2+(r&1);m=V[r]
 if 2<=r<=5 and 2<=f<=5:m+=3
 if f==0 or f==7:m-=1
 if r==0:m+=(0,0,8,0,4,0,8,0)[f]
 P[q]=m;G[q]=3*(min(f,7-f)+min(r,7-r))-6
 for d in range(4):
  a,b=D[d];x=r+a;y=f+b
  S[q*4+d]=x*4+(y>>1)if 0<=x<8 and 0<=y<8 else -1
T={};L=0;X=0;Nd=0
def ev(b,w,k,s):
 t=p=0
 for m,z in((b,1),(w,-1)):
  while m:
   q=(m&-m).bit_length()-1;m&=m-1
   j=q if z>0 else 31-q
   if k&B[q]:t+=130*z;p+=G[j]*z
   else:t+=100*z;p+=P[j]*z
 n=b.bit_count()+w.bit_count();v=t+p+int(t*(24-n)/96)
 return v if s==0 else -v
def ad(f,t,c,a,z):
 M.append(f|(t<<5)|(c<<10));C.append(a);Y.append(z)
def jp(f,q,g,a,b,o,t,c,C2,z):
 y=0
 for d in range(a,b+1):
  h=S[q*4+d]
  if h<0:continue
  l=S[h*4+d]
  if l<0 or o&B[l] or not t&B[h]:continue
  y=1;e=c|B[h]
  if not g and C2&B[l]:ad(f,l,1,e,z+N[l])
  else:jp(f,l,g,a,b,o&~B[h],t&~B[h],e,C2,z+N[l])
 if not y and c:ad(f,q,0,c,z)
def gn(b,w,k,s):
 global M,C,Y
 u,t=(b,w)if s==0 else(w,b);o=b|w;c=(0xF0000000,15)[s]
 M=[];C=[];Y=[];p=u;Q=[]
 while p:
  q=(p&-p).bit_length()-1;p&=p-1
  n=(k>>q)&1;a=0 if(s==0 or n)else 2;e=3 if n else 1 if s==0 else 3
  Q.append((q,n,a,e));jp(q,q,n,a,e,o&~B[q],t,0,c,N[q])
 if M:return
 for q,n,a,e in Q:
  for d in range(a,e+1):
   x=S[q*4+d]
   if x>=0 and not o&B[x]:M.append(q|(x<<5)|((c&B[x]and not n)<<10));C.append(0);Y.append(N[q]+N[x])
def mk(b,w,k,s,m,u,q):
 f=m&31;t=m>>5&31;v=B[f]|B[t]
 if s==0:b=b^B[f]|B[t];w&=~u
 else:w=w^B[f]|B[t];b&=~u
 k&=~u
 if k&B[f]:k^=v
 elif(m>>10)&1:k|=B[t]
 return b,w,k,0 if u else q+1
def ft(r,p):
 return r+p if r>99872 else r-p if r<-99872 else r
def sr(b,w,k,s,q,y,d,a,e,p):
 global Nd,X
 Nd+=1
 if L and Nd>=L:X=1;return 0
 if q>=40:return 0
 gn(b,w,k,s);n=len(M)
 if n==0:return -100000+p
 if y+p>=400:return 0
 z=C[0]!=0
 if p>=128 or d<=0 and not z:return ev(b,w,k,s)
 if d<0:d=0
 l=400-y-p;h=b|w<<32|k<<64|s<<96|q<<97|(l<<103 if l<=128 else 0)
 t=T.get(h);v=-1;c=0
 if t:
  if t[0]>=d:
   r=ft(t[2],-p)
   if t[1]==1 or t[1]==2 and r>=e or t[1]==3 and r<=a:return r
  v=t[3];c=t[4]
 o=sorted(range(n),key=lambda i:-(600*((M[i],C[i])==(v,c))or(500+C[i].bit_count()*8+(C[i]&k).bit_count()*2+((M[i]>>10)&1)if C[i] else 400*((M[i]>>10)&1)or 301*(M[i]==K[p*2])or 300*(M[i]==K[p*2+1])or min(H[s*1024+(M[i]&1023)],299))))
 a0=a;B2=-100001;m0=M[0];c0=C[0];M2=M[:];C2=C[:]
 for i in o:
  m=M2[i];u=C2[i]
  nb,nw,nk,nq=mk(b,w,k,s,m,u,q)
  r=-sr(nb,nw,nk,s^1,nq,y,d-1,-e,-a,p+1)
  if X:return 0
  if r>B2:B2=r;m0=m;c0=u
  if r>a:a=r
  if a>=e:
   if u==0 and not(m>>10)&1:
    if K[p*2]!=m:K[p*2+1]=K[p*2];K[p*2]=m
    H[s*1024+(m&1023)]+=d*d+1
   break
 T[h]=(d,3 if B2<=a0 else 2 if B2>=e else 1,ft(B2,p),m0,c0)
 return B2
def rt(b,w,k,s,q,y):
 global Nd,L,X,K,H
 K=[0]*260;H=[0]*2048
 gn(b,w,k,s);n=len(M)
 if n==0:return ''
 if n==1:return Y[0]
 M2=M[:];C2=C[:];Y2=Y[:];o=list(range(n));v=[0]*n;B2=''
 for d in range(1,65):
  L=0 if d==1 else 6000;Nd=0;X=0;a=-100001
  for i in o:
   m=M2[i];u=C2[i]
   nb,nw,nk,nq=mk(b,w,k,s,m,u,q)
   v[i]=-sr(nb,nw,nk,s^1,nq,y,d-1,-100001,-a,1)
   if X:break
   if v[i]>a:a=v[i]
  if X:break
  o=sorted(o,key=lambda i:-v[i])
  B2=Y2[o[0]]
  if v[o[0]]>=99872:break
 return B2
def ch(pos,ply):
 s=pos.split();z=s[0]
 b=sum(B[i]for i,c in enumerate(z)if c in 'bB');w=sum(B[i]for i,c in enumerate(z)if c in 'wW');k=sum(B[i]for i,c in enumerate(z)if c in 'BW')
 return rt(b,w,k,0 if s[1]=='b' else 1,int(s[2]),ply)
U=os.environ['MAKEFUN_ENV_URL']
def ps(p,b):
 q=urllib.request.Request(U+p,data=json.dumps(b).encode(),headers={'content-type':'application/json'})
 with urllib.request.urlopen(q)as r:return json.load(r)
while 1:
 g=ps('/game',{})
 if g['status']=='done':break
 while g['status']=='your_move':
  m=ch(g['position'],g['plies'])
  try:g=ps('/move',{'game':g['game'],'move':m})
  except Exception:g=ps('/move',{'game':g['game'],'move':g['legal_moves'][0]})
