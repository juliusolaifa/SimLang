from pathlib import Path
import mpmath as mp, struct, csv
new=Path(__file__).resolve().parent
mp.mp.dps=70
bits=lambda x:struct.pack('>d',float(x)).hex()
def invt(p,df):
    p=mp.mpf(p); df=mp.mpf(df)
    if p==mp.mpf('.5'):return mp.mpf(0)
    tail=min(p,1-p)
    def sf(t):return mp.betainc(df/2,mp.mpf('.5'),0,df/(df+t*t),regularized=True)/2
    a=mp.mpf(0);b=mp.mpf(1)
    while sf(b)>tail:b*=2
    for _ in range(200):
        m=(a+b)/2
        if sf(m)>tail:a=m
        else:b=m
    return (a+b)/2*(1 if p>mp.mpf('.5') else -1)
rows=[]
for law,a,b in [('Normal',0.,1.),('Normal',3.,4.),('Normal',-7.,.25),('Normal',0.,1e-300),('Normal',0.,1e300)]+[('StudentT',d,0.) for d in [1.,2.,5.,19.,49.,99.,1000.]]:
    for prob in [1e-10,.001,.025,.25,.5,.975,.999,1-1e-10]:
        q=mp.mpf(a)+mp.sqrt(mp.mpf(b))*mp.sqrt(2)*mp.erfinv(2*mp.mpf(prob)-1) if law=='Normal' else invt(prob,a)
        rows.append([f'{law}-{len(rows)+1:03}',law,bits(a),bits(b),bits(prob),bits(q)])
with (new/'QUANTILE_REFERENCES.tsv').open('w') as f:
    w=csv.writer(f,delimiter='\t',lineterminator='\n');w.writerow(['id','law','a_bits','b_bits','p_bits','q_bits']);w.writerows(rows)
print('references',len(rows),flush=True)
