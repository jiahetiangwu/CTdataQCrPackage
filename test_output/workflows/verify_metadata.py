from pathlib import Path
from bs4 import BeautifulSoup
import csv,json,hashlib,datetime,collections,re,os,tempfile,subprocess,sys
from decimal import Decimal
INPUT=Path(__file__).resolve().parent.parent
if len(sys.argv)<3:
    raise SystemExit('Usage: python3 workflows/verify_metadata.py output_directory /path/to/original/CTdataQCrPackage')
PKG=Path(sys.argv[2]).resolve()
dependency=json.loads((INPUT/'00_summary/package_dependency.json').read_text())
for relative,digest in dependency['files'].items():
    p=PKG/relative
    if not p.is_file() or hashlib.sha256(p.read_bytes()).hexdigest()!=digest:
        raise SystemExit('External original-package source differs from the pinned dependency: '+relative)
OUT=Path(sys.argv[1]).resolve() if len(sys.argv)>1 else Path(tempfile.mkdtemp(prefix="ctqc-standards-results-"))
OUT.mkdir(parents=True,exist_ok=True)
WORK=Path(os.environ.get('CTQC_AUDIT_SOURCES',tempfile.mkdtemp(prefix='ctqc-815-')))
if WORK.name=='sources': WORK=WORK.parent
(WORK/'sources').mkdir(parents=True,exist_ok=True)
for filename,url in [('sdtmig33.html','https://www.cdisc.org/standards/foundational/sdtmig/sdtmig-v3-3/html'),('SDTM_Terminology_2019-12-20.txt','https://evs.nci.nih.gov/ftp1/CDISC/SDTM/Archive/SDTM/SDTM%20Terminology%202019-12-20.txt')]:
    if not (WORK/'sources'/filename).exists():
        subprocess.run(['curl','--fail','--location','--max-time','60',url,'--output',str(WORK/'sources'/filename)],check=True)
REF=INPUT/'01_data/reference'
def rd(p,delimiter=','):
    with p.open(newline='',encoding='utf-8-sig') as f:return list(csv.DictReader(f,delimiter=delimiter))
def wr(name,rows,fields=None):
    with (OUT/name).open('w',newline='',encoding='utf-8-sig') as f:
        w=csv.DictWriter(f,fieldnames=fields or list(rows[0]));w.writeheader();w.writerows(rows)
def norm(s):return ' '.join(s.split())
sources=[dict(id='SDTMIG33',file='sdtmig33.html',url='https://www.cdisc.org/standards/foundational/sdtmig/sdtmig-v3-3/html',version='SDTMIG3.3 / SDTM1.7'),dict(id='CT20191220',file='SDTM_Terminology_2019-12-20.txt',url='https://evs.nci.nih.gov/ftp1/CDISC/SDTM/Archive/SDTM/SDTM%20Terminology%202019-12-20.txt',version='2019-12-20')]
for r in sources:
    p=WORK/'sources'/r['file'];r.update(bytes=p.stat().st_size,sha256=hashlib.sha256(p.read_bytes()).hexdigest(),retrieved_utc=datetime.datetime.fromtimestamp(p.stat().st_mtime,datetime.timezone.utc).isoformat())
wr('Official_Source_Provenance.csv',sources)
soup=BeautifulSoup((WORK/'sources/sdtmig33.html').read_text(),'html.parser')
official={}
for t in soup.find_all('table'):
    h=t.find_previous(['h1','h2','h3','h4','h5'])
    if h is None:continue
    for domain in ['DM','AE','LB']:
        if h.get_text(' ',strip=True)!=f'{domain} – Specification':continue
        for tr in t.find_all('tr')[1:]:
            c=[x.get_text(' ',strip=True) for x in tr.find_all(['td','th'],recursive=False)]
            if len(c)==7:official[(domain,c[0])]=dict(label=c[1],type={'Char':'character','Num':'numeric'}[c[2]],ct=c[3],role=c[4],core={'Req':'Required','Exp':'Expected','Perm':'Permissible'}[c[6]])
meta=rd(PKG/'inst/extdata/domain_metadata.csv');ct=rd(PKG/'inst/extdata/controlled_terminology.csv');rules=rd(PKG/'inst/extdata/qc_rules.csv')
core=[]
for r in meta:
    k=(r['domain'],r['variable']);o=official.get(k)
    diffs=[]
    if o is None:diffs.append('official variable not found')
    else:
        for a,b in [('published_core','core'),('sdtm_type','type'),('variable_label','label'),('role','role')]:
            if norm(r[a])!=norm(o[b]):diffs.append(a)
    core.append(dict(domain=r['domain'],variable=r['variable'],selected_for_qc=r['selected_for_qc'],package_published_core=r['published_core'],official_core=o['core'] if o else '',package_effective_core=r['effective_core'],package_type=r['sdtm_type'],official_type=o['type'] if o else '',official_ct_binding=o['ct'] if o else '',status='MATCH' if not diffs else 'DIFFERENCE',differing_fields='|'.join(diffs),source='SDTMIG33 '+{'DM':'5.2','AE':'6.2.1','LB':'6.3.6'}[r['domain']]))
wr('SDTMIG_Metadata_Verification.csv',core)
raw=rd(WORK/'sources/SDTM_Terminology_2019-12-20.txt','\t')
lists={r['Code']:r for r in raw if not r['Codelist Code']}
terms={(r['Codelist Code'],r['Code'],r['CDISC Submission Value']):r for r in raw if r['Codelist Code']}
verification=[]
for r in ct:
    k=(r['codelist_code'],r['term_nci_code'],r['term_submission_value']);o=terms.get(k);l=lists.get(r['codelist_code']);diffs=[]
    if not o:diffs.append('term key absent')
    else:
        for a,b in [('codelist_name','Codelist Name'),('term_synonyms','CDISC Synonym(s)'),('term_definition','CDISC Definition'),('term_preferred_term','NCI Preferred Term')]:
            if norm(r[a])!=norm(o[b]):diffs.append(a)
    if not l:diffs.append('codelist absent')
    else:
        if (r['extensible']=='TRUE')!=(l['Codelist Extensible (Yes/No)']=='Yes'):diffs.append('extensible')
        if r['codelist_submission_value']!=l['CDISC Submission Value']:diffs.append('codelist_submission_value')
    if r['ct_release']!='2019-12-20':diffs.append('release')
    verification.append(dict(codelist_code=r['codelist_code'],codelist=r['codelist_submission_value'],term_nci_code=r['term_nci_code'],term_submission_value=r['term_submission_value'],package_extensible=r['extensible'],official_extensible=l['Codelist Extensible (Yes/No)'] if l else '',status='MATCH' if not diffs else 'DIFFERENCE',differing_fields='|'.join(diffs),source='CT20191220'))
wr('Controlled_Term_Traceability.csv',verification)
listcheck=[]
for code in sorted({r['codelist_code'] for r in ct}):
    pkg={(r['term_nci_code'],r['term_submission_value']) for r in ct if r['codelist_code']==code}
    off={(r['Code'],r['CDISC Submission Value']) for r in raw if r['Codelist Code']==code}
    listcheck.append(dict(codelist_code=code,codelist=lists[code]['CDISC Submission Value'],package_terms=len(pkg),official_terms=len(off),missing_terms=len(off-pkg),extra_terms=len(pkg-off),extensible=lists[code]['Codelist Extensible (Yes/No)'],status='COMPLETE_MATCH' if pkg==off else 'DIFFERENCE'))
wr('Codelist_Completeness.csv',listcheck)
bindings=[]
for r in meta:
    if r['ct_validation_enabled']!='TRUE':continue
    officialct=official[(r['domain'],r['variable'])]['ct'];name=r['ct_codelist_submission_value'];allowed=r['ct_allowed_values']
    expected_subsets={'AESER':'Y|N','AESCONG':'Y|N','AESDISAB':'Y|N','AESDTH':'Y|N','AESHOSP':'Y|N','AESLIFE':'Y|N','AESMIE':'Y|N','LBDRVFL':'Y'}
    subset_expected=expected_subsets.get(r['variable'],'')
    listrows=[x for x in ct if x['codelist_submission_value']==name]
    expected_binding={'LBTESTCD':'LBTESTCD','LBSTRESU':'UNIT','LBNRIND':'NRIND','LBSTAT':'ND','LBDRVFL':'NY','AGEU':'AGEU','SEX':'SEX','RACE':'RACE','AESEV':'AESEV','AEOUT':'OUT'}.get(r['variable'],'NY')
    match=name==expected_binding and name in officialct and allowed==subset_expected and bool(listrows)
    bindings.append(dict(domain=r['domain'],variable=r['variable'],official_SDTMIG_ct_cell=officialct,package_codelist=name,expected_codelist=expected_binding,package_variable_subset=allowed,expected_variable_subset=subset_expected,extensible=listrows[0]['extensible'] if listrows else '',status='MATCH' if match else 'DIFFERENCE',basis='SDTMIG domain row plus project outline8.3.5/8.4.8/8.5 (subset and matching policy); CT20191220 codelist header'))
wr('Variable_CT_Bindings.csv',bindings)
# Pair test codes and names independently through the official shared NCI code.
codes=[r for r in ct if r['codelist_submission_value']=='LBTESTCD'];names=[r for r in ct if r['codelist_submission_value']=='LBTEST']
official_names=collections.defaultdict(list)
for r in raw:
    if r['Codelist Code']=='C67154':official_names[r['Code']].append(r['CDISC Submission Value'])
package_names=collections.defaultdict(list)
for r in names:package_names[r['term_nci_code']].append(r['term_submission_value'])
mappings=[]
for r in codes:
    p=sorted(package_names[r['term_nci_code']]);o=sorted(official_names[r['term_nci_code']])
    mappings.append(dict(test_code=r['term_submission_value'],nci_code=r['term_nci_code'],package_names='|'.join(p),official_names='|'.join(o),status='MATCH' if p==o and o else 'DIFFERENCE',source='CT20191220 C65047/C67154 join on NCI Code'))
wr('Laboratory_Code_Name_Mappings.csv',mappings)
params=json.loads(next(r for r in rules if r['rule_id']=='LB07')['parameters_json'])
units=[dict(test_code=c,implementation_basis='Project CUSTOM rule LB07; outline8.8.7',official_code_exists=any(r['test_code']==c for r in mappings),package_requires_unit=True,scope='Only seeded GLUC; no claim this is every test requiring units under SDTM',status='MATCH_PROJECT_SCOPE' if c=='GLUC' else 'REVIEW') for c in params['unit_required_tests']]
wr('Unit_Requirement_Scope.csv',units)
baseline=rd(INPUT/'01_data/baseline_findings.csv')
data={d:rd(REF/f'{d.lower()}.csv') for d in ['DM','AE','LB']}
groups=collections.defaultdict(list)
for r in baseline:groups[(r['rule_id'],r['domain'],r['variable'],r['severity'])].append(r)
values=[];representatives=[]
for k,issues in sorted(groups.items()):
    rule,domain,var,severity=k
    counts=collections.Counter(r['observed_value'] for r in issues)
    for value,n in counts.most_common():
        if rule=='GEN07':
            code='C65047' if var=='LBTESTCD' else 'C71620';header=lists[code]
            exact=any(r['Codelist Code']==code and r['CDISC Submission Value']==value for r in raw)
            values.append(dict(rule_id=rule,domain=domain,variable=var,observed_value=value,n_issues=n,pinned_term_exact_match=exact,official_list_extensible=header['Codelist Extensible (Yes/No)'],interpretation='Outside pinned extensible codelist; review extension provenance, not automatically confirmed clinical/data error',source='CT20191220 '+code))
    for issue in issues[:3]:
        original=data[domain][int(issue['row_id'])-1] if issue['row_id'] else {}
        representatives.append(dict(rule_id=rule,domain=domain,row_id=issue['row_id'],subject_id=issue['subject_id'],variable=var,observed_value=issue['observed_value'],expected_value=issue['expected_value'],severity=severity,original_context=json.dumps({v:original.get(v) for v in ['LBTESTCD','LBTEST','LBSTRESN','LBSTNRLO','LBSTNRHI','LBNRIND','AESER','AEOUT','AESDTH','AESHOSP','AESEQ','AETERM','AESTDTC','AEENDTC'] if v in original})))
wr('Baseline_Terminology_Compatibility.csv',values)
wr('Baseline_Representative_Records.csv',representatives)
summary=dict(metadata_rows=len(core),selected_metadata_rows=sum(r['selected_for_qc']=='TRUE' for r in core),metadata_differences=[r for r in core if r['status']!='MATCH'],term_rows=len(verification),term_differences=[r for r in verification if r['status']!='MATCH'],codelists=len(listcheck),codelist_differences=[r for r in listcheck if r['status']!='COMPLETE_MATCH'],bindings=len(bindings),binding_differences=[r for r in bindings if r['status']!='MATCH'],lab_mappings=len(mappings),lab_mapping_differences=[r for r in mappings if r['status']!='MATCH'],unit_scope=units,baseline_findings=len(baseline))
# Verify the 8.5 selected-vs-supporting scope and all effective core settings.
support={('AE','AEGRPID'),('LB','LBORRESU'),('LB','LBREASND'),('LB','VISIT')}
scope=[]
outline=(INPUT/'00_summary/outline_source_snapshot.txt').read_text()
for d,next_heading in [('DM','#### **8.5.2'),('AE','#### **8.5.3'),('LB','### **8.6')]:
    start=outline.index(f'#### **8.5.{["DM","AE","LB"].index(d)+1}')
    text=outline[start:outline.index(next_heading,start)]
    listed=re.findall(r'^\| ([A-Z][A-Z0-9]+) \| (Character|Numeric) \|',text,re.M)
    for var,typ in listed:
        r=next(x for x in meta if (x['domain'],x['variable'])==(d,var))
        expected_selected=(d,var) not in support
        passed=(r['selected_for_qc']=='TRUE')==expected_selected and r['sdtm_type']==typ.lower() and r['effective_core']==r['published_core'] and (r['required_value_check']=='TRUE')==(expected_selected and r['published_core']=='Required')
        scope.append(dict(domain=d,variable=var,outline_type=typ,expected_selected=expected_selected,package_selected=r['selected_for_qc'],effective_core=r['effective_core'],required_value_check=r['required_value_check'],status='MATCH' if passed else 'DIFFERENCE',basis='Outline8.5 supporting-only fields excluded; effective_core equals official published_core'))
wr('Outline_Selected_Scope_Verification.csv',scope)
summary['scope_rows']=len(scope);summary['scope_differences']=[r for r in scope if r['status']!='MATCH']
rounding=[]
for issue in baseline:
    if issue['rule_id']!='LB06':continue
    r=data['LB'][int(issue['row_id'])-1];v=Decimal(r['LBSTRESN']);lo=Decimal(r['LBSTNRLO']);hi=Decimal(r['LBSTNRHI'])
    independent='LOW' if v<lo else 'HIGH' if v>hi else 'NORMAL'
    nearest=lo if v<lo else hi if v>hi else v
    rounding.append(dict(row_id=issue['row_id'],subject_id=issue['subject_id'],result=str(v),lower=str(lo),upper=str(hi),submitted_indicator=r['LBNRIND'],independent_exact_indicator=independent,disagrees=r['LBNRIND']!=independent,distance_to_boundary=str(abs(v-nearest)),rounds_to_boundary_at_limit_precision=v.quantize(Decimal(1).scaleb(nearest.as_tuple().exponent))==nearest,interpretation='Exact-value project rule disagreement; rounding proximity is descriptive, not an authorized rounding policy'))
wr('Baseline_LB06_Numeric_Review.csv',rounding)
summary['LB06_independent_disagreements']=sum(r['disagrees'] for r in rounding)
summary['LB06_rounds_to_boundary']=sum(r['rounds_to_boundary_at_limit_precision'] for r in rounding)
compat=[]
interpretation={
 ('GEN07','LBSTRESU'):('PINNED_EXTENSIBLE_CT_EXTENSION_REVIEW','All five submitted unit tokens absent from pinned UNIT; codelist extensible. Warnings follow project policy; extension provenance not supplied by frozen CSV.','Retain warnings and document extension policy; no silent unit conversion or blanket false-positive label.'),
 ('GEN07','LBTESTCD'):('PINNED_EXTENSIBLE_CT_EXTENSION_REVIEW','BUN absent from pinned LBTESTCD; codelist extensible. A consistent extension name does not violate LB01.','Retain extension warning; do not silently replace BUN or infer its study definition.'),
 ('LB01','LBTESTCD, LBTEST'):('CONFIRMED_PINNED_MAPPING_MISMATCH','Pinned NCI shared-code mapping is PLAT -> Platelets; source uses Platelet. Confirms exact submission-name mismatch under this profile, not a clinical measurement error.','Retain ERROR under current profile; any synonym acceptance changes expected output and needs prior joint communication.'),
 ('LB06','LBSTRESN, LBSTNRLO, LBSTNRHI, LBNRIND'):('CONFIRMED_PROJECT_NUMERIC_DISAGREEMENT','Exact numeric comparisons disagree with submitted range indicators; per-record boundary distances and descriptive rounding proximity exported.','Retain WARNING; do not add a rounding tolerance without an agreed policy and revised tests.'),
 ('AE01','AESER, AEOUT, AESDTH, AESLIFE, AESHOSP, AESDISAB, AESCONG, AESMIE'):('REVIEW_SERIOUSNESS_CONTRADICTION','Reported non-serious status conflicts with an affirmative seriousness criterion in these records; which value is correct needs source/clinical review.','Retain ERROR under declared consistency rule; no clinical adjudication or automatic correction.'),
 ('AE04','STUDYID, USUBJID, AESEQ, AETERM, AESTDTC, AEENDTC'):('REVIEW_DUPLICATE_CANDIDATES','Repeated event-signature records have distinct record keys; identical event descriptors alone do not prove duplicate data entry.','Retain WARNING and every affected record; no merging or deletion.')}
for (rule,domain,var,severity),issues in sorted(groups.items()):
    cls,basis,action=interpretation[(rule,var)]
    compat.append(dict(rule_id=rule,domain=domain,variable=var,severity=severity,n_findings=len(issues),compatibility_class=cls,evidence=basis,disposition=action))
wr('Reference_Data_Compatibility_Assessment.csv',compat)
ruleids=[f'GEN{i:02}' for i in range(1,11)]+[f'DM{i:02}' for i in range(1,4)]+[f'AE{i:02}' for i in range(1,5)]+[f'LB{i:02}' for i in range(1,8)]+[f'CD{i:02}' for i in range(1,4)]
wr('Rule_Stability_And_Change_Control.csv',[dict(rule_id=r['rule_id'],rule_name=r['rule_name'],expected_id_present=r['rule_id'] in ruleids,source_type=r['source_type'],reporting_unit=r['reporting_unit'],severity_policy=r['severity_policy'],changed_this_phase=False,change_control='No implementation or rule-definition changes. Future ID/applicability/severity/unit/expected-output changes require both developers to be informed before implementation.') for r in rules])
fingerprints=[]
for relative in sorted(dependency['files']):
    p=PKG/relative
    fingerprints.append(dict(scope='package_source',file=relative,sha256=hashlib.sha256(p.read_bytes()).hexdigest()))
for p in sorted(REF.rglob('*')):
    if p.is_file():fingerprints.append(dict(scope='frozen_reference',file=str(p.relative_to(REF)),sha256=hashlib.sha256(p.read_bytes()).hexdigest()))
wr('Source_And_Reference_Fingerprints.csv',fingerprints)
(OUT/'Metadata_Audit_Summary.json').write_text(json.dumps(summary,indent=2))
print(json.dumps({k:(len(v) if isinstance(v,list) else v) for k,v in summary.items()},indent=2))
for name in ['metadata_differences','term_differences','codelist_differences','binding_differences','lab_mapping_differences']:
    if summary[name]:print(name,json.dumps(summary[name][:8]))

print("Audit results saved to", OUT)
