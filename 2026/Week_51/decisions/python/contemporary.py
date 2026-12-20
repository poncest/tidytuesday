import pandas as pd, sys
def load(path):
    x=pd.ExcelFile(path,engine='odf'); out=[]
    for s,c in [('Table_1b','England'),('Table_1c','Wales'),('Table_1d','Northern Ireland')]:
        df=x.parse(s,header=6,dtype=str).rename(columns={'2025 (prov.)':'2025'})
        df['Area']=df.County.str.replace(r"\s*(\([^)]*\)|\[[^]]*\])","",regex=True); df['Country']=c
        out.append(df.melt(id_vars=['County','Area','Country'],var_name='Year',value_name='raw'))
    w=pd.concat(out); w['Year']=w.Year.astype(int)
    w['available']=w.raw!='x'; w['n']=pd.to_numeric(w.raw,errors='coerce')
    return w
