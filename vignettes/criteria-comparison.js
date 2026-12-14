(() => {
  const root = document.getElementById('criteria-pairs');
  const {labels, effects, success} = JSON.parse(document.getElementById('criteria-data').textContent);
  const get = selector => root.querySelector(selector);
  const pct = (x, digits = 0) => (100 * x).toFixed(digits) + '%';
  const median = values => {
    const ns = values.filter(Number.isFinite).sort((a, b) => a - b);
    const mid = Math.floor(ns.length / 2);
    return ns.length ? (ns[mid] + ns[ns.length - 1 - mid]) / 2 : '–';
  };

  // Index each row once per pair. Only the first four groups enter the denominator.
  function compare(col, row) {
    const groups = [[], [], [], [], []];
    success.forEach((decisions, k) => {
      const a = decisions[col], b = decisions[row];
      const group = a == null || b == null ? 4 : a === b ? (a ? 2 : 3) : (a ? 0 : 1);
      groups[group].push(effects[k]);
    });
    const n = effects.length - groups[4].length;
    const top = groups[0].length / n, right = groups[1].length / n;
    return {col, row, groups, n, top, right, agree: (groups[2].length + groups[3].length) / n};
  }

  const hint = 'Hover over or tap a point for effect sizes and sample sizes.';
  root.innerHTML = `
    <label>Compare <select><option value="-1">All pairs</option>
      ${labels.map((s, i) => `<option value="${i}">${s} with the others</option>`).join('')}
    </select></label>
    <div class="overview"></div>
    <div class="summary" aria-live="polite"></div>
    <div class="detail"><div class="plane"></div><div class="outcomes"></div></div>
    <div class="readout"></div>
    <p>FReD aligns the signs so the original effect is positive or zero.
    The dashed line marks equal effects. Negative replication effects point in the opposite direction.
    Larger symbols indicate larger replication samples on a logarithmic scale.</p>`;

  // Both directions use the same scale. The neutral corner counts both kinds of agreement.
  function tile({top, right, agree}) {
    const fill = x => `rgba(17, 120, 186, ${Math.min(x * 1.8, .85)})`;
    return `<svg viewBox="0 0 80 62" aria-hidden="true">
      <path d="M0 0H80L40 31H0Z" fill="${fill(top)}"/>
      <path d="M80 0V62H40V31Z" fill="${fill(right)}"/>
      <text x="22" y="20" font-weight="${top > right ? 750 : 400}">${pct(top)}</text>
      <text x="60" y="50" font-weight="${right > top ? 750 : 400}">${pct(right)}</text>
      <text x="20" y="50" font-size="12">${pct(agree)}</text>
    </svg>`;
  }

  const menu = get('select');
  const overview = get('.overview');
  let selected = [0, 2];
  function showOverview() {
    const focus = Number(menu.value);
    overview.className = focus < 0 ? 'overview matrix' : 'overview bars';
    overview.innerHTML = focus < 0 ? `
      <div class="guide"></div>` : `
      <div class="bar"><b>Other criterion</b><span>Selected only</span><span>Other only</span><b>Agree</b></div>`;

    const buttons = [];
    let initial;
    function addPair(i, j) {
      const pair = compare(i, j);
      const {top, right, agree, n} = pair;
      const button = document.createElement('button');
      button.type = 'button';
      button.disabled = !n;
      button.title = n ? `${labels[i]} only ${pct(top, 1)}, ${labels[j]} only ${pct(right, 1)}, agreement ${pct(agree, 1)} (n = ${n})` : 'No jointly classified rows';
      button.setAttribute('aria-label', button.title);
      if (!n) button.textContent = '–';
      else if (focus < 0) button.innerHTML = tile(pair);
      else {
        button.className = 'bar';
        button.innerHTML = `<span>${labels[j]}</span>
          <span><i style="width:${pct(top, 2)}"></i>${pct(top)}</span>
          <span><i style="width:${pct(right, 2)}"></i>${pct(right)}</span>
          <span>${pct(agree)}</span>`;
      }
      button.onclick = () => {
        selected = [i, j];
        buttons.forEach(b => b.setAttribute('aria-pressed', b === button));
        if (focus < 0) {
          get('.guide').innerHTML = `${tile(pair)}
            <div><b>Selected pair · ${n} rows</b><br>
            ▲ ${labels[i]} only<br>
            ▶ ${labels[j]} only<br>
            Bottom left — agreement</div>`;
          overview.querySelectorAll('.criterion').forEach((label, k) =>
            label.classList.toggle('marked', selected.includes(k)));
        }
        showEffects(pair);
      };
      buttons.push(button);
      overview.append(button);
      if (n && selected.includes(i) && selected.includes(j)) initial = button;
    }
    labels.forEach((name, j) => {
      if (focus >= 0) {
        if (j !== focus) addPair(focus, j);
        return;
      }
      for (let i = 0; i < j; i++) addPair(i, j);
      const label = document.createElement('span');
      label.className = 'criterion';
      label.style.gridColumn = `${j + 1} / -1`;
      label.textContent = name;
      overview.append(label);
    });
    (initial || get('button:enabled'))?.click();
  }

  // Use the full correlation range, including negative replication effects.
  function showEffects({col, row, groups, n, agree, top, right}) {
    const a = labels[col], b = labels[row];
    const gap = Math.abs(top - right);
    const higher = top > right ? a : b;
    get('.summary').innerHTML = `<strong>${a} and ${b}</strong><br>
      Agreement on ${pct(agree, 1)} of ${n} eligible rows.
      ${gap ? `${higher} has the higher success rate by ${(100 * gap).toFixed(1)} percentage points.` : 'The success rates are equal.'}`;

    const x = r => 48 + 332 * r, y = r => 178 - 158 * r;
    const svg = `<svg viewBox="0 0 400 380" role="img" aria-label="Original versus replication effects for ${a} and ${b}">
      ${[0, .25, .5, .75, 1].map(t => `
        <path class="gridline" d="M${x(t)} 20V336 M48 ${y(2*t-1)}H380"/>
        <text x="${x(t)}" y="354">${t}</text>
        <text x="29" y="${y(2*t-1)+4}">${2*t-1}</text>`).join('')}
      <path d="M48 178H380" stroke="currentColor" opacity=".6"/>
      <path d="M48 178L380 20" stroke="currentColor" stroke-dasharray="5 4"/>
      <text x="214" y="375">Original effect (r)</text>
      <text transform="translate(11,178) rotate(-90)">Replication effect (r)</text>
      <g class="points"></g></svg>`;
    get('.plane').innerHTML = svg;
    const outcomes = [a + ' only', b + ' only', 'Both indicate success', 'Both indicate failure', 'Excluded'];
    const marks = ['▲', '▶', '●', '○', '×'];
    const legend = get('.outcomes');
    legend.innerHTML = `<b>Show or hide outcomes</b>
      <div class="group"><span>Outcome</span><span>Rows</span><span>Share</span><span>Median<br>replication n</span></div>` +
      groups.map((g, k) => `<button type="button" class="group" aria-pressed="${k !== 4}" ${g.length ? '' : 'disabled'}>
        <span><b class="mark${k}">${marks[k]}</b> ${outcomes[k]}</span>
        <span>${g.length}</span><span>${k === 4 ? '–' : pct(g.length / n, 1)}</span>
        <span>${median(g.map(d => d[3]))}</span></button>`).join('') +
      '<p>Excluded rows lack a success or failure decision from one or both criteria.</p>';

    const readout = get('.readout');
    readout.textContent = hint;
    const buttons = legend.querySelectorAll('button');
    // Draw the smaller disagreement group last to reduce overplotting.
    const order = top > right ? [0, 1] : [1, 0];
    for (const k of [4, 3, 2, ...order]) {
      const layer = document.createElementNS('http://www.w3.org/2000/svg', 'g');
      layer.classList.add('mark' + k);
      layer.innerHTML = groups[k].map(([o, r, no, nr]) => {
        const size = 2 + Math.log10(Math.max(nr, 1));
        const shape = ['M0 -1.2L1 1H-1Z', 'M1.2 0L-1 1V-1Z', '', '', 'M-1 -1L1 1M1 -1L-1 1'][k];
        const title = `${outcomes[k]} · Original r = ${o.toFixed(2)} (n = ${no ?? '?'}) · Replication r = ${r.toFixed(2)} (n = ${nr ?? '?'})`;
        return `<g transform="translate(${x(o)} ${y(r)}) scale(${size})" data-label="${title}">
          ${shape ? `<path d="${shape}"/>` : '<circle r="1"/>'}</g>`;
      }).join('');
      get('.points').append(layer);
      layer.style.display = k === 4 ? 'none' : '';
      buttons[k].onclick = () => {
        layer.style.display = layer.style.display ? '' : 'none';
        buttons[k].setAttribute('aria-pressed', !layer.style.display);
        readout.textContent = hint;
      };
    }
    get('.points').onpointerover = event => {
      const point = event.target.closest('[data-label]');
      if (point) readout.textContent = point.dataset.label;
    };
  }
  menu.onchange = showOverview;
  if (root.clientWidth < 560) menu.value = '0';
  showOverview();
})();
