(() => {
  function element(parent, type, cls, text) {
    const node = document.createElement(type);
    node.className = cls;
    if (text !== undefined) node.textContent = text;
    parent.appendChild(node);
    return node;
  }

  function setupMap(root) {
    if (root.childElementCount) return;
    const {ports, metrics, start, end, groups} = JSON.parse(root.dataset.series);
    const count = start.length;
    const colors = ["#107e76","#4364b4","#d47727","#844488","#81982b","#b53d54"];
    const color = k => !k ? "#d8dee4" : colors[k-1] || "hsl(" + (k*137.5%360) + " 48% 44%)";
    const key = element(root,"div","an-lines");
    const used = new Set(groups.flat(2));
    [...used].sort((a,b) => a-b).forEach(k => {
      const label = element(key,"span","", k ? "กลุ่ม " + k : "ข้อมูลไม่พอ");
      label.style.setProperty("--swatch",color(k));
    });
    const caption = element(root,"label","an-pick","เลือกช่วงเพื่อดูวันที่และกลุ่มของแต่ละพอร์ต");
    const select = element(caption,"select","form-control");
    start.forEach((date,i) => select.add(new Option(date + " ถึง " + end[i],i)));
    const cells = [];
    const axes = [];
    function axis() {
      element(root,"div","an-axis-name","วันเริ่มช่วง");
      axes.push(element(root,"div","an-axis"));
    }
    axis();
    metrics.forEach((label,i) => {
      element(root,"div","an-metric",label);
      ports.forEach((name,j) => {
        const title = element(root,"div","an-port",name);
        const bar = element(root,"div","an-bar");
        const series = groups[i][j];
        const badge = element(title,"b","");
        // Avoid hairline seams between adjacent cells at fractional pixel widths.
        bar.style.backgroundColor = color(series[0]);
        series.forEach((k,t) => {
          const strip = element(bar,"span","");
          strip.style.backgroundColor = color(k);
          strip.title = name + " · " + start[t] + " ถึง " + end[t] + (k ? " · กลุ่ม " + k : " · ข้อมูลไม่พอ");
        });
        cells.push({bar,badge,series});
        function point(e) {
          const rect = bar.getBoundingClientRect();
          show(Math.max(0,Math.min(count-1,Math.floor(count*(e.clientX-rect.left)/rect.width))));
        }
        bar.addEventListener("pointermove",point);
        bar.addEventListener("click",point);
      });
    });
    axis();
    const foot = element(root,"div","an-foot");
    function show(i) {
      select.selectedIndex = i;
      foot.textContent = "ช่วงที่ " + (i+1) + " จาก " + count + " · " + start[i] + " ถึง " + end[i];
      root.style.setProperty("--at",100*i/count + "%");
      cells.forEach(({badge,series}) => badge.textContent = series[i] || "–");
    }
    root.style.setProperty("--step",100/count + "%");
    select.onchange = () => show(select.selectedIndex);
    show(count - 1);
    // Always leave a gap on either side of the endpoint labels, even for short series.
    function drawAxis() {
      const width = axes[0].clientWidth;
      if (!width) return;
      axes.forEach(axis => {
        axis.replaceChildren();
        const first = element(axis,"span","",start[0]);
        const size = first.offsetWidth;
        const gap = 18;
        if (count < 2 || width < 2*size+gap) return;
        element(axis,"span","",start[count-1]).style.right = "0";
        const ticks = Math.min(count, Math.floor((width+gap)/(size+gap)));
        let left = size + gap;
        for (let i=1; i<ticks-1; i++) {
          const t = Math.floor(count*(i+.5)/ticks);
          const x = (t+.5)*width/count - size/2;
          if (x < left || x+size+gap > width-size) continue;
          element(axis,"span","",start[t]).style.left = x + "px";
          left = x+size+gap;
        }
      });
    }
    new ResizeObserver(drawAxis).observe(axes[0]);
  }
  $(document).on("shiny:value", e => {
    if (e.name === "op2hm") requestAnimationFrame(() => document.querySelectorAll(".an-map").forEach(setupMap));
  });
  $(() => {
    document.querySelectorAll(".an-files .progress-bar").forEach(bar => {
      new MutationObserver(() => {
        if (bar.textContent === "Upload complete") bar.textContent = "อัปโหลดแล้ว";
      }).observe(bar,{childList:true});
    });
  });
  document.addEventListener("toggle",e => {
    if (e.target.open && e.target.closest(".an-page")) {
      $(window).trigger("resize");
    }
  },true);
})();
