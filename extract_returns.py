import csv,re,html,os
from pathlib import Path
import pymupdf as f
base=Path(os.environ['TX_PROJECT_DESKTOP']); raw=base/'raw'
races='governor lieutenant-governor attorney-general comptroller land-commissioner agriculture-commissioner railroad-commissioner'.split()
u22='https://civictexas.com/elections/results/2022-11-08-general/'
u26='https://www.sos.texas.gov/sites/default/files/form-library/documents/county-by-county-canvass-report-nov-3-2026-general-elec.pdf'
def num(s): return int(s.replace(',',''))
def key(s): return re.sub('[^a-z]','',s.lower())
def rows(t): return [[html.unescape(re.sub('<[^>]+>',' ',v)).strip() for v in re.findall(r'<td\b[^>]*>(.*?)</td>',r,re.S)] for r in re.findall(r'<tr\b[^>]*>(.*?)</tr>',t,re.S) if '<td' in r]
wide=[];long=[];audit=[]
def collect(y,r,meta,by_county,total,url):
 assert len(by_county)==len({key(c) for c,v in by_county})==254,(y,r,len(by_county))
 assert all(len(v)==len(meta)+1 and sum(v[:-1])==v[-1] for _,v in by_county),(y,r,'row')
 sums=[sum(v[j] for _,v in by_county) for j in range(len(total))]
 assert sums==total,(y,r,sums,total)
 parties=[p for n,p in meta]; di=parties.index('D');ri=parties.index('R')
 for county,v in by_county:
  wide.append((y,r,county,v[di],v[ri],v[-1]-v[di]-v[ri],v[-1]))
  long.extend((y,r,county,n,p,x) for (n,p),x in zip(meta,v))
 audit.extend((y,r,n,p,254,a,t,a-t,url) for (n,p),a,t in zip(meta+[('TOTAL','ALL')],sums,total))
d=f.open(raw/'texas-2026-county-canvass.pdf')
for j,r in enumerate(races):
 tabs=re.findall(r'<table\b.*?</table>',(raw/f'2022-{r}.html').read_text(encoding='utf-8'),re.S)
 ct=[(a[0],list(map(num,a[1:]))) for a in rows(max(tabs,key=lambda x:x.count('<tr')))]
 s22={}
 for n,v,*_ in rows(tabs[0]):
  m=re.fullmatch(r'(.*?)\s+(REP|DEM|LIB|GRN|W-I)',' '.join(n.split()))
  s22[num(v)]=(m[1],dict(REP='R',DEM='D',LIB='L',GRN='G',**{'W-I':'W'})[m[2]])
 totals=[sum(v[i] for _,v in ct) for i in range(len(ct[0][1])-1)]
 assert len(totals)==len(s22) and set(totals)==set(s22),(r,totals,s22)
 collect(2022,r,[s22[t] for t in totals],ct,totals+[sum(s22)],u22+r)
 lookup={key(c):c for c,v in ct}
 start=63+18*j
 first=[s.strip() for s in d[start].get_text().splitlines()]
 header=' '.join(first[first.index('County')+1:next(i for i,x in enumerate(first[:-1]) if key(x) in lookup and re.fullmatch(r'[\d, ]+',first[i+1]))])
 meta=re.findall(r'\s*([^\[\]]+?)\s*\[([RDLGW])\](?:\s*\(I\))?',header)
 fixes={'BUCKINGH AM':'BUCKINGHAM','MIDDLETO N':'MIDDLETON','ROSENTHA L':'ROSENTHAL','MCCORMIC K':'MCCORMICK','SAMUELSO N':'SAMUELSON','ECHAVARRI A-GARZA':'ECHAVARRIA-GARZA','MAJOISHIN GRA':'MAJOISHINGRA'}
 for old,new in fixes.items(): meta=[(n.replace(old,new),p) for n,p in meta]
 k=len(meta)+1; county=[];total=None
 for pg in range(start,start+18):
  lines=[s.strip() for s in d[pg].get_text().splitlines()]
  for i,line in enumerate(lines):
   if key(line) not in lookup and line!='TOTAL VOTES': continue
   nums=[]
   for v in lines[i+1:i+1+k]:
    if not re.fullmatch(r'[\d, ]+',v): break
    nums.extend(map(num,v.split()))
    if len(nums)>=k: break
   if not nums and line!='TOTAL VOTES': continue
   assert len(nums)==k,(r,pg,line,nums,k)
   if line=='TOTAL VOTES':total=nums
   else:county.append((lookup[key(line)],nums))
 assert total is not None and sorted(c for c,v in county)==sorted(c for c,v in ct)
 collect(2026,r,meta,county,total,f'{u26}#page={start+1}')
for name,header,data in [
 ('county_votes_2022_2026.csv','year office county dem_votes rep_votes other_votes total_votes',wide),
 ('county_candidate_votes_2022_2026.csv','year office county candidate party votes',long),
 ('statewide_reconciliation.csv','year office candidate_or_total party counties summed_county_votes published_statewide_votes difference source',audit)]:
 with (base/name).open('w',encoding='utf-8-sig',newline='') as file:
  w=csv.writer(file);w.writerow(header.split());w.writerows(sorted(data))
print(len(wide),len(long),len(audit))
