// Release a moth on each double-click
document.addEventListener("dblclick", e => {
  const logo = e.target.closest("#diviana-logo");
  if (!logo) return;
  const size = 1.5;
  const r = logo.getBoundingClientRect(), w = innerWidth, h = innerHeight;
  const random = (a, b) => a + Math.random() * (b - a);

  // Correlated random walk, steering away from screen edges
  let x = r.left+r.width/2, y = r.top+r.height/2, angle = random(-Math.PI/6, 2*Math.PI/3);
  const points = [], turn = 4*Math.PI/9, margin = Math.max(40, 18*size);
  const advance = (a,d) => [x+d*Math.cos(a), y+d*Math.sin(a)];
  const stepLength = () => random(.05,.25)*Math.min(w,h);
  const steer = target => {
    const delta = target-angle;
    return angle+Math.max(-turn,Math.min(turn,Math.atan2(Math.sin(delta),Math.cos(delta))));
  };
  const inside = ([u,v]) => u > 0 && u < w && v > 0 && v < h;
  let path = `M ${x} ${y}`;
  for (let i = 0; i < 10; i++) {
    const step = stepLength();
    let next = i ? angle+random(-turn,turn) : angle;
    if (!inside(advance(next,2*step))) next = steer(Math.atan2(h/2-y,w/2-x));
    const p = advance(next,step);
    if (!inside(p)) break;
    points.push(p); [x,y] = p; angle = next;
  }

  // Steer towards the nearest edge, still taking random steps
  const edges = [x,w-x,y,h-y];
  const outward = [Math.PI,0,-Math.PI/2,Math.PI/2][edges.indexOf(Math.min(...edges))];
  while (x > -margin && x < w+margin && y > -margin && y < h+margin) {
    const jitter = Math.cos(angle-outward) > 0 ? random(-Math.PI/3,Math.PI/3) : 0;
    angle = steer(outward+jitter);
    const p = advance(angle,stepLength());
    points.push(p); [x,y] = p;
  }
  for (let i = 0; i < points.length-1; i++) {
    const [x,y] = points[i], [u,v] = points[i+1];
    path += ` Q ${x} ${y} ${(x+u)/2} ${(y+v)/2}`;
  }
  path += ` L ${points[points.length-1].join(" ")}`;

  // Small SVG moth in the colours of the Diviana logo
  const moth = document.createElement("div");
  moth.className = "flying-moth";
  moth.setAttribute("aria-hidden", "true");
  moth.style.cssText = `position:fixed;left:0;top:0;width:${18*size}px;height:${15*size}px;perspective:${30*size}px;` +
    "pointer-events:none;z-index:9999;offset-rotate:auto 90deg;offset-anchor:center;";
  moth.style.offsetPath = `path("${path}")`;
  const wing = `<path d="M0 -3 C-9 -17 -29 -25 -32 -16 C-35 -6 -25 5 -13 5
      C-25 12 -20 23 -11 21 Q-3 19 0 3Z"
      fill="#bc805d" stroke="#301b14" stroke-width="2.5" stroke-linejoin="round"/>
    <path d="M-4 0 Q-18 -15 -28 -15 Q-27 -5 -4 0 M-4 5 Q-18 7 -15 17 Q-7 16 -4 5Z"
      fill="#f1d8b4"/>`;
  moth.innerHTML = [-1,1].map(side => `
    <div style="position:absolute;top:0;width:50%;height:100%;
        left:${side < 0 ? 0 : 50}%;transform-origin:${side < 0 ? "right" : "left"} center">
      <svg viewBox="${side < 0 ? -34 : 0} -24 34 56" width="100%" height="100%">
        <g transform="scale(${-side} 1)">${wing}</g>
      </svg>
    </div>`).join("");
  document.body.append(moth);

  // Each wing folds upwards around its own hinge
  const flaps = Array.from(moth.children, (wing, i) => wing.animate(
    [{transform:"rotateY(0deg)"}, {transform:`rotateY(${i === 0 ? 78 : -78}deg)`}],
    {duration:75, direction:"alternate", iterations:Infinity, easing:"ease-in-out"}));
  moth.animate([{offsetDistance:"0%"}, {offsetDistance:"100%"}],
    {duration:random(4500,5500), fill:"forwards"}).onfinish = () => {
    flaps.forEach(flap => flap.cancel()); moth.remove();
  };
});
