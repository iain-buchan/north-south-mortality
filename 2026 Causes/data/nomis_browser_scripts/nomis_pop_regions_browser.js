/* nomis_pop_regions_browser.js – mid-year population estimates for the nine regions of England, 1981–2025.

   Why: the ONS table of deaths by region needs a population for each region. ../nomis_pop_nsl_1981_2025.csv holds
   the same estimates summed to North, South and London, and the regional file is checked against it cell by cell.
   Public data only: NOMIS NM_31_1 (population estimates by five-year age band), the nine regions of England, males
   and females, and the 19 age groups with NOMIS age codes 1–19 (under 1, 1–4, 5–9, then five-year groups to 85 and over).

   Run: open https://www.nomisweb.co.uk/ in a browser, open the developer console, paste this whole file, then
        const out = await nomisPopRegions();     // 45 requests, one for each year, about a minute
   out.csv is the CSV text, one row for each region, sex and age group with a column for each year; out.sha is its
   SHA-256; out.meta records the rows received for each year (342 = 9 regions x 2 sexes x 19 age groups); out.flags
   counts the values by NOMIS status. The same origin is needed because the NOMIS API does not send CORS headers.
   ../nomis_pop_regions_1981_2025.csv is out.csv from the run of 16 December 2026. */
window.nomisPopRegions = async function nomisPopRegions() {
  const API = '/api/v01/dataset/';
  const REG = { 2013265921: ['E12000001', 'North East'], 2013265922: ['E12000002', 'North West'],
                2013265923: ['E12000003', 'Yorkshire and The Humber'], 2013265924: ['E12000004', 'East Midlands'],
                2013265925: ['E12000005', 'West Midlands'], 2013265926: ['E12000006', 'East of England'],
                2013265927: ['E12000007', 'London'], 2013265928: ['E12000008', 'South East'],
                2013265929: ['E12000009', 'South West'] };          // NOMIS calls E12000006 'East'
  const SEX = { 5: 'M', 6: 'F' };
  const AGES = Array.from({ length: 19 }, (_, i) => i + 1);
  const YEARS = Array.from({ length: 45 }, (_, i) => 1981 + i);
  const EXPECTED = Object.keys(REG).length * 2 * AGES.length;

  // a request that fails, or comes back short, is tried again (four attempts in all)
  const retry = async (fn, what) => {
    for (let a = 1; ; a++) {
      try { return await fn(); } catch (e) { if (a === 4) throw new Error(what + ': ' + e.message); }
      await new Promise(r => setTimeout(r, 3000 * a));
    }
  };
  const cells = {}; const meta = {}; const flags = {};
  for (const y of YEARS) {
    const url = API + 'NM_31_1.data.csv?geography=' + Object.keys(REG).join(',') + '&date=' + y + '&sex=5,6&age=' + AGES.join(',') +
      '&measures=20100&select=DATE,GEOGRAPHY,GEOGRAPHY_CODE,SEX,AGE,OBS_VALUE,OBS_STATUS';
    const rows = await retry(async () => {
      const r = await fetch(url);
      if (!r.ok) throw new Error('HTTP ' + r.status);
      const lines = (await r.text()).trim().split('\n').map(l => l.trim().split(',').map(x => x.replace(/"/g, '')));
      if (lines.length - 1 !== EXPECTED) throw new Error((lines.length - 1) + ' rows, expected ' + EXPECTED);
      return lines;
    }, 'year ' + y);
    const col = {}; rows[0].forEach((h, i) => { col[h.toUpperCase()] = i; });
    for (const h of ['DATE', 'GEOGRAPHY', 'GEOGRAPHY_CODE', 'SEX', 'AGE', 'OBS_VALUE', 'OBS_STATUS']) if (!(h in col)) throw new Error('no column ' + h);
    for (const f of rows.slice(1)) {
      const reg = REG[f[col.GEOGRAPHY]]; const sex = SEX[f[col.SEX]]; const age = Number(f[col.AGE]); const v = Number(f[col.OBS_VALUE]);
      if (!reg || !sex || !AGES.includes(age) || Number(f[col.DATE]) !== y || reg[0] !== f[col.GEOGRAPHY_CODE] || !(v > 0) || v !== Math.round(v))
        throw new Error('unexpected row in ' + y + ': ' + f.join(','));
      const k = reg[0] + '|' + sex + '|' + age + '|' + y;
      if (k in cells) throw new Error('duplicate cell ' + k);
      cells[k] = v; flags[f[col.OBS_STATUS]] = (flags[f[col.OBS_STATUS]] || 0) + 1;
    }
    meta[y] = rows.length - 1;
  }
  const out = ['code,region,sex,age,' + YEARS.join(',')];
  for (const id of Object.keys(REG)) for (const sex of ['M', 'F']) for (const age of AGES)
    out.push([REG[id][0], REG[id][1], sex, age].concat(YEARS.map(y => cells[REG[id][0] + '|' + sex + '|' + age + '|' + y])).join(','));
  if (Object.keys(cells).length !== EXPECTED * YEARS.length) throw new Error('cells: ' + Object.keys(cells).length);
  const csv = out.join('\n') + '\n';
  const hash = await crypto.subtle.digest('SHA-256', new TextEncoder().encode(csv));
  const sha = Array.from(new Uint8Array(hash)).map(b => b.toString(16).padStart(2, '0')).join('');
  return { marker: 'NOMIS_POP_REGIONS_V1', rows: out.length - 1, cells: Object.keys(cells).length, flags, meta, sha, csv };
};
