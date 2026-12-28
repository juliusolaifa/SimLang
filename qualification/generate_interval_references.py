from pathlib import Path
import csv, struct
import mpmath as mp
dest=Path(__file__).resolve().parent
mp.mp.dps=80
bits=lambda x:struct.pack('>d',float(x)).hex()
def tq(df):
    p=mp.mpf(.975); tail=1-p; a=mp.mpf(0); b=mp.mpf(4)
    for _ in range(260):
        m=(a+b)/2
        sf=mp.betainc(mp.mpf(df)/2,mp.mpf('.5'),0,df/(df+m*m),regularized=True)/2
        if sf>tail:a=m
        else:b=m
    return (a+b)/2
rows=[]
for n in [20,50,100]:
    for shift in [0,3]:
        x=[float(shift+((j*17)%23-11)/8) for j in range(n)]
        xx=list(map(mp.mpf,x)); m=sum(xx)/n
        s=mp.sqrt(sum((xx[i]-xx[j])**2 for i in range(n) for j in range(i+1,n))/(n*(n-1)))
        for law in ['StudentT','Normal']:
            q=tq(n-1) if law=='StudentT' else mp.sqrt(2)*mp.erfinv(2*mp.mpf(.975)-1)
            h=q*s/mp.sqrt(n)
            rows.append([f'{n}-{shift}-{law}',str(n),law,','.join(map(bits,x)),bits(m),bits(s),bits(q),bits(m-h),bits(m+h)])
with (dest/'INTERVAL_REFERENCES.tsv').open('w') as f:
    w=csv.writer(f,delimiter='\t',lineterminator='\n');w.writerow(['id','n','law','x_bits','mean_bits','sd_bits','q_bits','lower_bits','upper_bits']);w.writerows(rows)
