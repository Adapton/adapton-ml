"""Report 022 copy propagation. All checks and counts outside timed runs."""
import subprocess,sys,json,statistics as st
shape=sys.argv[1]
for n in [4096,16384,32768]:
    ends=[]
    for seed in [12345,12346,12347]:
        def run(k,mode):
            args=['./'+('count' if mode=='count' else 'time')+'-run',str(n),shape,str(seed),str(k),mode,'sites']
            rows=[list(map(int,line.split())) for line in subprocess.check_output(args,text=True).splitlines()]
            assert len(rows)==33 and len(set(tuple(r[-2:]) for r in rows[1:]))==32
            return rows
        check=run(6,'check')
        counts=run(6,'count')
        fresh=run(0,'check')
        assert [row[7:] for row in counts]==[row[7:] for row in check]
        assert [row[7] for row in counts]==[row[7] for row in fresh]
        traces={0:[],6:[]}
        for i in range(7):
            for k in ([0,6] if (seed+i)%2 else [6,0]):
                timed=run(k,'time')
                assert [x[-2:] for x in timed]==[x[-2:] for x in counts]
                traces[k].append([x[0] for x in timed])
        print('SITES',json.dumps([shape,n,seed,counts,traces],separators=(',',':')),flush=True)
        ends.append([st.median(x[-1] for x in traces[k]) for k in (0,6)]+
                    [sum(x[j] for x in counts[1:]) for j in (6,7)])
    f,a,visited,changes=map(st.median,zip(*ends))
    print('RESULT',shape,n,f,a,round(f/a,2),visited,changes,flush=True)
