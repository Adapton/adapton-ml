import csv,json
from pathlib import Path
root=Path(__file__).resolve().parent
load=lambda name:list(csv.DictReader((root/name).open()))
html="""<!doctype html><html lang="en"><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1"><title>Repair costs and chunk size</title><style>
body{font:16px/1.5 system-ui;color:#17352f;background:#fcfaf5;max-width:950px;margin:auto;padding:4%}h1,h2{font:2.35em Georgia;letter-spacing:-.025em}h2{font-size:1.6em;margin-top:1.6em}small{color:#476b60}p{max-width:76ch}select{padding:6px;border:1px solid #9cac9b;border-radius:.4em;background:white;font:inherit;margin:.3em}table{font-variant-numeric:tabular-nums;border-collapse:collapse;width:100%;text-align:right;white-space:nowrap}th,td{padding:8px;border-bottom:1px solid #d5dfd9}th:first-child,td:first-child{text-align:left}div{overflow:auto}b{color:#007262}strong{color:#a54c19}.bar{height:12px;margin:4px 0;background:#117767}.bar+ .bar{background:#b95e29}td.plot{width:33%;min-width:145px}a{color:#176b62}</style>
<small>REPORT 36 · NATIVE OCAML FOLLOW-UP · 29 DEC 2026</small>
<h1>Where does repair time go?</h1>
<p>Most of the work happens inside the chunk scanner. The first table compares the shared checker’s original Array.mapi implementation with a loop filling a new array. Both engines use the same checker. The panel reads the edited chunk every nine edits.</p>
<label>Client <select id="client"><option value="direct">Standing · tree</option><option value="hybrid">Standing · indexed</option><option value="peer">Jane Street Incremental</option></select></label>
<div id="scans"></div>
<p>Scan share estimates time in the scanner during edits before the panel query. Separate diagnostic runs counted visits to slots in the edited and downstream chunks. Full-session milliseconds include opening, 3,200 edits and scheduled panel reads. Change compares the loop with Array.mapi.</p>
<h2>Which chunk size wins?</h2>
<p>The next comparison uses the loop, the same 100k-slot programs and exactly the same edit addresses at every K. It disables panel reads because changing the chunk size changes what the panel counts. Smaller K gives shorter chunks and more graph nodes to build.</p>
<label>Edits <select id="work"><option value="scope100">Ordinary</option><option value="reach">Reach</option></select></label>
<label>Interval <select id="phase"><option value="full_ms">Opening through 3,200 edits</option><option value="edit128_ms">Opening through 128 edits</option><option value="open_ms">Opening alone</option><option value="late_ms">Final 2,048 edits alone</option></select></label>
<div id="chart"></div>
<p id="winner"></p>
<p>Times in ms. Shorter bars are faster. Each view rescales to its own longest time. Reach targets bindings used across chunk boundaries at K=9. The scan and chunk experiments have different panel schedules. Compare times within each experiment.</p>
<h2>Smaller chunks under a higher height limit</h2>
<p>At K=5 the Incremental graph exceeded its configured height of 8,192. This separate run sets the limit to 16,384 for both K=5 and K=6. It follows the same controls above.</p><div id="extra"></div>
<p>Three seeds, median of trial medians. Six timed trials per scanner, five at each main K, six in the height-limit follow-up. Independent oracle checks cover the first 128 edits and opening. Results apply to the native toy checker on this laptop. See <a href="https://adapton.github.io/adapton-reports/036/">Report 36</a> for the original experiment.</p>
<script>const [summary,levels,deep]=DATA;
const names={single:'50k · one name',scope:'50k · eight names',scope100:'100k · eight names',reach:'100k · Reach'};
function table(headers, rows){return '<table><tr>'+headers.map(x=>'<th>'+x+'</th>').join('')+'</tr>'+rows.map(row=>'<tr>'+row.map((v,i)=>'<td'+(i===5&&row.length===6?' class="plot"':'')+'>'+v+'</td>').join('')+'</tr>').join('')+'</table>'}
function draw(data,id){
 const phase=document.querySelector('#phase').value, work=document.querySelector('#work').value;
 const group=data.filter(r=>r.case===work), best=key=>group.filter(r=>r.client===key).sort((x,y)=>x[phase]-y[phase])[0].K;
 const max=Math.max(...group.map(r=>+r[phase]));
 const rows=group.filter(r=>r.client==='direct').map(r=>{
 const a=+r[phase],b=+group.find(t=>t.client==='peer'&&t.K===r.K)[phase];
 return [r.K,+r.chunks,Math.round(r.mean_slots),a.toFixed(2),b.toFixed(2),[a,b].map(x=>'<div class="bar" style="width:'+100*x/max+'%"></div>').join('')]});
 document.getElementById(id).innerHTML=table(['K','Chunks','Mean slots','<b>Standing</b>','<strong>Incremental</strong>',''],rows);
 if(id==='chart')document.getElementById('winner').innerHTML='Lowest median for this interval · <b>Standing K='+best('direct')+'</b> · <strong>Incremental K='+best('peer')+'</strong>';
}
function update(){
 document.getElementById('scans').innerHTML=table(['Workload','Scan share','Slots/edit','Downstream','Original ms','Loop ms','Change'],summary.filter(r=>r.client===document.querySelector('#client').value).map(r=>[names[r.case],(+r.scan_pct).toFixed(1)+'%',Math.round(r.slots_per_edit),(+r.downstream_slot_pct).toFixed(1)+'%',(+r.old_full_ms).toFixed(2),(+r.new_full_ms).toFixed(2),(+r.full_change_pct).toFixed(1)+'%']));
 draw(levels,'chart');draw(deep,'extra')
}
document.querySelectorAll('select').forEach(x=>x.onchange=update);update()
</script></html>"""
(root/'repair-costs.html').write_text(html.replace('DATA',json.dumps([load(x) for x in ('summary.csv','levels.csv','deep-levels.csv')])))
