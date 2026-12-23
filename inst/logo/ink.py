import math, subprocess
import numpy as np, cv2
import cairocffi as cairo
from PIL import Image, ImageDraw, ImageFont
from fontTools.ttLib import TTFont
H=2400; W=2078; S=H/600; cx=W/2
def smooth(n,sig,rng): 
    x=rng.standard_normal(n+8*int(sig)+1); k=np.exp(-.5*(np.arange(-3*int(sig),3*int(sig)+1)/sig)**2); y=np.convolve(x,k/k.sum(),'same')[4*int(sig):4*int(sig)+n]; return y/(y.std()+1e-9)
def spline(p,n=400):
    p=np.array(p,float); t=np.r_[0,np.cumsum(np.hypot(*np.diff(p,axis=0).T)**.5)]; 
    P=np.vstack([2*p[0]-p[1],p,2*p[-1]-p[-2]]); T=np.r_[-(t[1]-t[0]),t,2*t[-1]-t[-2]]; out=[]
    for u in np.linspace(0,t[-1]-1e-9,n):
        i=min(np.searchsorted(T,u,'right')-1,len(p)-1); i=max(i,1); t0,t1,t2,t3=T[i-1:i+3]; a,b,c_,d=P[i-1:i+3]
        A=(t1-u)/(t1-t0)*a+(u-t0)/(t1-t0)*b; B=(t2-u)/(t2-t1)*b+(u-t1)/(t2-t1)*c_; C=(t3-u)/(t3-t2)*c_+(u-t2)/(t3-t2)*d
        D=(t2-u)/(t2-t0)*A+(u-t0)/(t2-t0)*B; E=(t3-u)/(t3-t1)*B+(u-t1)/(t3-t1)*C; out.append((t2-u)/(t2-t1)*D+(u-t1)/(t2-t1)*E)
    return np.array(out)
def make(seed,variant):
    rng=np.random.default_rng(seed); sf=cairo.ImageSurface(cairo.FORMAT_A8,W,H); k=cairo.Context(sf); k.set_line_cap(cairo.LINE_CAP_ROUND)
    def brush(P,w,dry=.0,jit=.6):
        P=np.asarray(P,float); L=np.r_[0,np.cumsum(np.hypot(*np.diff(P,axis=0).T))]; n=max(40,int(L[-1]/(1.2*S))); s=np.linspace(0,L[-1],n)
        Q=np.stack([np.interp(s,L,P[:,i]) for i in(0,1)],1)
        if n>60: Q+=np.stack([smooth(n,18,rng),smooth(n,18,rng)],1)*jit*S
        w=np.interp(np.linspace(0,1,n),np.linspace(0,1,len(np.atleast_1d(w))),np.atleast_1d(w))*S*(1+.07*smooth(n,9,rng))
        T=np.gradient(Q,axis=0); N=np.stack([-T[:,1],T[:,0]],1)/(np.hypot(*T.T)[:,None]+1e-9); nb=max(5,int(w.max()/(.8*S)))
        dl=np.interp(np.linspace(0,1,n),np.linspace(0,1,len(np.atleast_1d(dry))),np.atleast_1d(dry))
        for b in range(nb):
            f=(b+.5)/nb*2-1; lvl=rng.normal(0,1)*.6+smooth(n,14,rng)*.7; on=lvl>(-4+4.6*dl)
            for i in range(n-1):
                if on[i]:
                    a=Q[i]+N[i]*f*w[i]/2*.92; c=Q[i+1]+N[i+1]*f*w[i+1]/2*.92; k.set_line_width(max(w[i]/nb*2.0,.5*S)); k.set_source_rgba(0,0,0,1); k.move_to(*a); k.line_to(*c); k.stroke()
    TX,TY=cx-14*S,H*.765; Lh=H*.42; Rm=W*.205; ti=math.radians(12); ca,sa=math.cos(ti),math.sin(ti)
    def G(u,v): return np.stack([TX+u*ca+v*sa,TY+u*sa-v*ca],-1)
    ph=[0,.05,.15,.27,.37,.43,.48,.53,.59,.67,.80,1.0]; pr=[.02,.09,.32,.63,.90,1.0,.93,.70,.40,.17,.075,.05]
    # the whole top is one line: down the stem, spinning out, spinning in, to the tip
    M=2600; q=np.linspace(0,1,M); hs=np.interp(q,[0,.10,.22,.55,.86,1],[1.0,.72,.57,.42,.16,.0]); r=np.interp(hs,ph,pr)*Rm; r=np.convolve(np.pad(r,60,'edge'),np.ones(121)/121,'valid')
    tr=np.interp(q,[0,.10,.22,.55,.86,1],variant['turns']); f=2*math.pi*tr+.4
    r=r*(1+.045*smooth(M,150,rng)); u=r*np.cos(f)+.010*Rm*smooth(M,200,rng); v=hs*Lh-r*.23*np.sin(f)+.012*Lh*smooth(M,220,rng)*np.clip(hs*6,0,1)
    front=.5+.5*np.sin(f); wd=np.interp(q,[0,.08,.2,.5,.9,1],[7.5,6,3.6,3.4,3.6,5.5])*(.55+.75*front**1.4)
    brush(G(u,v),wd,dry=np.interp(q,[0,.3,1],[.02,.16,.10])*(1.5-front),jit=.35)
    # weight on the shaded side, a loose contour on the other
    g=lambda side,h0,h1,e=1.0:[G(side*np.interp(h,ph,pr)*Rm*e,h*Lh+(.012*Lh)) for h in np.linspace(h0,h1,9)]
    brush(spline(g(1,.40,.03,1.02)),[3,9,12,9,4],dry=[.05,.3,.55]); brush(spline(g(-1,.40,.10,1.03)),[1.5,3.2,2],dry=.2)
    brush(spline(g(1,.62,.47,1.0)),[2,5,3],dry=.25)
    # swing of the wobble
    c0=G(0,.45*Lh)
    for R_,a0,a1,w in((1.42,-.55,.75,[1,3.4,.8]),(1.40,math.pi-.40,math.pi+.85,[1,3.0,.8]),(1.72,math.pi-.05,math.pi+.62,[.8,2.2,.6])):
        t=np.linspace(a0,a1,80); e=np.stack([R_*Rm*np.cos(t),R_*Rm*.27*np.sin(t)],1); rot=np.array([[ca,-sa],[sa,ca]]); brush(c0+e@rot.T,w,dry=[.1,.35,.6])
    # clock: marks only, thrown down quickly
    RX,RY=W*.345,H*.092
    for i in range(12):
        if i in variant['skip']: continue
        a=i*math.pi/6+rng.normal(0,.02); big=i%3==0; r0,r1=(.80,1.0) if big else (.89,1.0); r1+=rng.normal(0,.02)
        p=[(TX+RX*x*math.sin(a),TY-RY*x*math.cos(a)) for x in(r0,(r0+r1)/2,r1)]; brush(spline(p,40),[4.6,5.4,2.6] if big else [2.6,3,1.4],dry=.12,jit=.2)
    # the shadow is the hand
    a=math.radians(113); e=np.array([TX+RX*.74*math.sin(a),TY-RY*.74*math.cos(a)]); o=np.array([TX,TY]); d=e-o; nn=np.array([-d[1],d[0]])/np.hypot(*d)
    brush(spline([o+d*.03,o+d*.35+nn*3*S,o+d*.7+nn*1.5*S,e]),[2,9,11,7,1.5],dry=[.05,.35,.75])
    sf.flush(); A=np.frombuffer(sf.get_data(),np.uint8).reshape(H,sf.get_stride())[:,:W].astype(np.float32)/255
    n=cv2.GaussianBlur(rng.standard_normal((H,W)).astype(np.float32),(0,0),1.1*S); n/=n.std(); A=np.clip((cv2.GaussianBlur(A,(0,0),.55*S)+.055*n-.5)*5+.5,0,1); return A
f = TTFont('jost-latin-300-normal.woff2'); f.flavor = None; f.save('jost-light.ttf')

INK, PAPER = (22, 22, 24), (255, 254, 251)

def lettering(im, fill):
    d = ImageDraw.Draw(im); fo = ImageFont.truetype('jost-light.ttf', int(68*S)); t = 'hmslite'; tk = 6*S
    w = [fo.getlength(c) for c in t]; x = (W-sum(w)-tk*6)/2
    for c, z in zip(t, w): d.text((x, H*.245), c, font=fo, fill=fill, anchor='ls'); x += z+tk

def hexagon(r): return [(W/2+r*math.sin(i*math.pi/3), H/2-r*math.cos(i*math.pi/3)) for i in range(6)]

# seed: the hand of the drawing; turns: how often the line goes round on its way down
A = make(9, dict(turns=[0, .2, 1.0, 4.6, 8.2, 9.0], skip=(0, 1)))
mask = Image.fromarray((A*255).astype(np.uint8))
im = Image.new('RGB', (W, H), PAPER); im.paste(INK, (0, 0), mask); lettering(im, INK)
outer = Image.new('L', (W, H), 0); ImageDraw.Draw(outer).polygon(hexagon(H/2), fill=255)
inner = Image.new('L', (W, H), 0); ImageDraw.Draw(inner).polygon(hexagon(H/2-4.5*S), fill=255)
o = Image.new('RGB', (W, H), INK); o.paste(im, (0, 0), inner); o.putalpha(outer)
o.resize((1036, 1200), Image.LANCZOS).save('hmslite-hex.png')
o.resize((240, 278), Image.LANCZOS).save('logo.png', optimize=True)

# vector version, traced from the same drawing
lettering(mask, 255)
Image.fromarray(np.where(np.array(mask) > 127, 0, 255).astype(np.uint8)).save('trace.pgm')
subprocess.run(['potrace', '-b', 'svg', '-k', '.5', '-t', '4', 'trace.pgm', '-o', 'trace.svg'], check=True)
g = open('trace.svg').read(); g = g[g.index('<g '):g.index('</g>')+4].replace('#000000', '#161618')
pt = lambda r: ' '.join(f'{x:.1f},{y:.1f}' for x, y in hexagon(r))
open('hmslite-hex.svg', 'w').write(f'''<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {W} {H}" width="{W//4}" height="{H//4}">
<polygon points="{pt(H/2)}" fill="#161618"/>
<polygon points="{pt(H/2-4.5*S)}" fill="#fffefb"/>
{g}
</svg>
''')
