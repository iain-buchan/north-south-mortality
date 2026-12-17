/* ons_region_boundaries_browser.js – outlines of the nine regions of England, for the maps of script 19.

   Why: script 19 draws death rates in the nine regions as two maps, and needs the outline of each region.
   Public data only: the layer 'Regions (December 2025) Boundaries EN BUC' of the ONS Open Geography Portal
   (item e66e8ccbf35344b3bd283fc68556eb15): boundaries generalised to 500 m and clipped to the coastline at mean
   high water.

   Run: open https://open-geography-portalx-ons.hub.arcgis.com/datasets/ons::regions-december-2025-boundaries-en-buc
        in a browser, open the developer console, paste this whole file, then
        const out = await onsRegionBoundaries();     // two requests, a second or two
   out.csv is the CSV text, one row for each point of each ring: the region's code and name, the part of the region
   (the mainland or an island), the ring within the part (ring 1 is the outline of the part; this layer has no
   holes), the place of the point in the ring, and its easting and northing in metres on the British National Grid
   (EPSG:27700, the layer's own coordinates, rounded by the server to whole metres). Each ring ends at the point
   where it starts. out.sha is the SHA-256 of out.csv; out.meta gives, for each region, its parts, rings and points,
   and its area worked out from the points beside the area that ONS records for it.
   ons_region_boundaries_december_2025_buc.csv is out.csv from the run of 17 December 2026
   (SHA-256 f898fa388e12d1e9795b0b1b06cf07e8c550afaed876cc70f1315f822ac1ee10).

   Source: Office for National Statistics licensed under the Open Government Licence v.3.0.
   Contains OS data © Crown copyright and database right 2026. */
window.onsRegionBoundaries = async function onsRegionBoundaries() {
  const LAYER = 'https://services1.arcgis.com/ESMARspQHYMw9BZ9/arcgis/rest/services/Regions_December_2025_Boundaries_EN_BUC/FeatureServer/0';
  const REG = { E12000001: 'North East', E12000002: 'North West', E12000003: 'Yorkshire and The Humber', E12000004: 'East Midlands', E12000005: 'West Midlands',
                E12000006: 'East of England', E12000007: 'London', E12000008: 'South East', E12000009: 'South West' };
  const get = async (url) => { const r = await fetch(url); if (!r.ok) throw new Error('HTTP ' + r.status + ' for ' + url); return r.json(); };
  const info = await get(LAYER + '?f=json');
  if (info.name !== 'RGN_DEC_2025_EN_BUC' || info.geometryType !== 'esriGeometryPolygon' || info.extent.spatialReference.latestWkid !== 27700) throw new Error('not the layer expected: ' + info.name);
  // one request: nine features, coordinates on the British National Grid (EPSG:27700, the layer's own), rounded by the server to whole metres
  const query = LAYER + '/query?where=1%3D1&outFields=RGN25CD,RGN25NM,Shape__Area&orderByFields=RGN25CD&outSR=27700&geometryPrecision=0&f=geojson';
  const gj = await get(query);
  if (gj.error) throw new Error(JSON.stringify(gj.error));
  if (!gj.features || gj.features.length !== 9 || (gj.properties && gj.properties.exceededTransferLimit)) throw new Error('features: ' + (gj.features && gj.features.length));
  const rows = ['code,region,part,ring,point,easting,northing']; const meta = []; const seen = {};
  for (const f of gj.features) {
    const code = f.properties.RGN25CD; const name = REG[code];
    if (!name || name !== f.properties.RGN25NM || seen[code]) throw new Error('unexpected region: ' + code + ' ' + f.properties.RGN25NM);
    seen[code] = true;
    const g = f.geometry; const parts = g.type === 'Polygon' ? [g.coordinates] : g.type === 'MultiPolygon' ? g.coordinates : null;
    if (!parts) throw new Error('geometry: ' + g.type);
    let rings = 0, points = 0, holes = 0, area = 0;
    parts.forEach((poly, p) => poly.forEach((ring, k) => {
      const a = ring[0], b = ring[ring.length - 1];
      if (ring.length < 4 || a[0] !== b[0] || a[1] !== b[1]) throw new Error('open ring in ' + code);
      let s = 0;                                      // signed area by the shoelace formula; the first ring of a part is its outline, later rings are holes
      ring.forEach((pt, i) => {
        if (!Number.isInteger(pt[0]) || !Number.isInteger(pt[1]) || pt[0] < 0 || pt[0] > 700000 || pt[1] < 0 || pt[1] > 700000) throw new Error('coordinate off the grid in ' + code + ': ' + pt);
        rows.push([code, name, p + 1, k + 1, i + 1, pt[0], pt[1]].join(','));
        if (i) s += ring[i - 1][0] * pt[1] - pt[0] * ring[i - 1][1];
      });
      rings++; points += ring.length; if (k) holes++; area += (k ? -1 : 1) * Math.abs(s) / 2;
    }));
    meta.push({ code, name, parts: parts.length, rings, holes, points, area_km2: Math.round(area / 1e4) / 100, ons_area_km2: Math.round(f.properties.Shape__Area / 1e4) / 100 });
  }
  const csv = rows.join('\n') + '\n';
  const hash = await crypto.subtle.digest('SHA-256', new TextEncoder().encode(csv));
  const sha = Array.from(new Uint8Array(hash)).map(b => b.toString(16).padStart(2, '0')).join('');
  return { marker: 'ONS_REGION_BOUNDARIES_V1', layer: info.name, item: info.serviceItemId, last_edit: new Date(info.editingInfo.dataLastEditDate).toISOString(), crs: gj.crs || null, query,
           rows: rows.length - 1, bytes: csv.length, meta, sha, csv };
};
