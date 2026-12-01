"""Convert an rgcam project (.dat) into one pickle per scenario and query,
<scenario>__<query>.pkl (spaces in the query name replaced by "_"), without R.

Usage: python extract_dat.py <project.dat> <output_folder>
See README.md in this folder."""
import sys, os
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import rparse
src, out = sys.argv[1], sys.argv[2]
os.makedirs(out, exist_ok=True)
o = rparse.load(src)
tag, prj = o.value[0]
for scen, sv in zip(prj.attrs['names'].value, prj.value):
    for q, qv in zip(sv.attrs['names'].value, sv.value):
        df = rparse.to_df(qv)
        df.to_pickle(os.path.join(out, f"{scen}__{q.replace(' ', '_')}.pkl"))
        print(scen, q, df.shape)
