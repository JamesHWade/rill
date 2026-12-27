// Draws Orientation as a stream. The page is ordinary text. This measures where
// each pick and topic ended up, then draws the water past them and sets a stone
// beside each pick. The otter floats at the next one to read.
(function () {
  const svgns = "http://www.w3.org/2000/svg";
  let river = null;

  const topWithin = (stream, element) =>
    element.getBoundingClientRect().top - stream.getBoundingClientRect().top;

  const bend = (from, to) => {
    const half = (to.y - from.y) / 2;
    return `C${from.x} ${from.y + half} ${to.x} ${to.y - half} ${to.x} ${to.y}`;
  };

  function shape(className, d, width) {
    const path = document.createElementNS(svgns, "path");
    path.setAttribute("class", className);
    path.setAttribute("d", d);
    if (width) path.setAttribute("stroke-width", width);
    return path;
  }

  // The edge of the water along a path, a little wider here and narrower there.
  function outline(path, width, sway, phase) {
    const total = path.getTotalLength();
    const steps = Math.max(8, Math.round(total / 14));
    const left = [];
    const right = [];
    for (let step = 0; step <= steps; step += 1) {
      const at = (total * step) / steps;
      const point = path.getPointAtLength(at);
      const ahead = path.getPointAtLength(Math.min(total, at + 1));
      const behind = path.getPointAtLength(Math.max(0, at - 1));
      const run = Math.hypot(ahead.x - behind.x, ahead.y - behind.y) || 1;
      const across = { x: -(ahead.y - behind.y) / run, y: (ahead.x - behind.x) / run };
      const taper = Math.min(1, 0.35 + at / 70, 0.42 + (total - at) / 150);
      const wave = (near, far, shift) => (width / 2) * taper *
        (1 + sway * Math.sin(at / near + phase + shift) + (sway / 2) * Math.sin(at / far + shift / 2));
      const l = wave(47, 19, 0);
      const r = wave(38, 23, 2);
      left.push([point.x + across.x * l, point.y + across.y * l]);
      right.unshift([point.x - across.x * r, point.y - across.y * r]);
    }
    const ring = [...left, ...right];
    const middle = (a, b) => `${(a[0] + b[0]) / 2} ${(a[1] + b[1]) / 2}`;
    return `M${middle(ring.at(-1), ring[0])}${ring
      .map((point, index) =>
        `Q${point[0]} ${point[1]} ${middle(point, ring[(index + 1) % ring.length])}`)
      .join("")}Z`;
  }

  // Where the water goes: from the heading, past each pick, to the topics.
  function course(stream, bed, wide) {
    const picks = Array.from(stream.querySelectorAll(".orientation-step"));
    const sides = wide ? [0.64, 0.36, 0.62] : [0.56, 0.44, 0.55];
    const heading = stream.querySelector(".stream-spring h1");
    const topics = stream.querySelector(".orientation-themes h2");
    const mouth = topics || stream.querySelector(".stream-mouth");
    const lead = wide ? 26 : 16;
    const stops = [{
      x: bed / 2,
      y: topWithin(stream, heading) + lead + (picks.length ? 0 : wide ? 46 : 18)
    }];
    picks.forEach(function (pick, index) {
      stops.push({
        x: bed * sides[index % sides.length],
        y: topWithin(stream, pick.querySelector("h2")) + (wide ? 22 : 14)
      });
    });
    stops.push({
      x: bed * (topics ? (wide ? 0.36 : 0.3) : 0.42),
      y: topWithin(stream, mouth) + 14
    });
    return { picks, stops };
  }

  // One path through the stops, and how far along it each stop is.
  function trunkThrough(stops, bed) {
    let d = `M${stops[0].x} ${stops[0].y}`;
    const lengths = [0];
    stops.slice(1).forEach(function (to, index) {
      const from = stops[index];
      if (to.y - from.y > 190) {
        const middle = {
          x: (from.x + to.x) / 2 + bed * 0.2 * (index % 2 ? 1 : -1),
          y: (from.y + to.y) / 2
        };
        d += bend(from, middle) + bend(middle, to);
      } else {
        d += bend(from, to);
      }
      lengths.push(shape("", d).getTotalLength());
    });
    return { d, lengths };
  }

  // A narrower channel to each topic, as wide as the topic has stories.
  function forksTo(stream, from, wide) {
    return Array.from(stream.querySelectorAll(".orientation-theme-count")).map(function (pool) {
      const box = pool.getBoundingClientRect();
      const origin = stream.getBoundingClientRect();
      const to = {
        x: box.left - origin.left + box.width / 2,
        y: box.top - origin.top + box.height / 2
      };
      const drop = (to.y - from.y) * 0.82;
      const count = Number(pool.dataset.count);
      return {
        d: `M${from.x} ${from.y}C${from.x} ${from.y + drop} ${from.x + 4} ${to.y} ${to.x} ${to.y}`,
        bank: (wide ? 11 : 5) + Math.min(count, 12) * (wide ? 1.9 : 0.9),
        water: (wide ? 2 : 1) + Math.min(count, 12) * (wide ? 1.15 : 0.6)
      };
    });
  }

  function draw(stream) {
    const bed = Number.parseFloat(getComputedStyle(stream).gridTemplateColumns);
    if (!bed) return;
    const wide = bed > 100;
    const { picks, stops } = course(stream, bed, wide);
    const { d, lengths } = trunkThrough(stops, bed);
    const forks = forksTo(stream, stops.at(-1), wide);
    const svg = stream.querySelector(".river");
    const width = wide ? 25 : 11;

    svg.replaceChildren(shape("trunk", d));
    const trunk = svg.firstChild;
    const mask = document.createElementNS(svgns, "mask");
    mask.id = "river-so-far";
    mask.setAttribute("maskUnits", "userSpaceOnUse");
    Object.entries({ x: -50, y: -50, width: bed + 100, height: 99999 })
      .forEach(([name, value]) => mask.setAttribute(name, value));
    mask.append(shape("so-far", d, width * 2));
    const filled = shape("bed is-filled", outline(trunk, width, 0.26, 0));
    filled.setAttribute("mask", "url(#river-so-far)");
    svg.append(
      ...forks.map(fork => shape("fork is-bank", fork.d, fork.bank)),
      shape("bed is-bank", outline(trunk, width * 1.95, 0.16, 1.3)),
      ...forks.map(fork => shape("fork is-water", fork.d, fork.water)),
      shape("bed is-water", outline(trunk, width, 0.26, 0)),
      mask,
      filled
    );

    picks.forEach(function (pick, index) {
      const stone = pick.querySelector(".stone");
      stone.style.left = `${stops[index + 1].x}px`;
      stone.style.top = `${stops[index + 1].y}px`;
    });
    const next = picks.findIndex(pick => pick.classList.contains("is-next"));
    river = { stream, svg, trunk, stops, lengths, home: next + 1 };
    placeOtter(lengths[river.home]);
    stream.classList.add("is-drawn");
  }

  // The water behind the otter is the way the Reader has come.
  function placeOtter(length) {
    const point = river.trunk.getPointAtLength(length);
    const otter = river.stream.querySelector(".stream-otter");
    otter.style.left = `${point.x}px`;
    otter.style.top = `${point.y}px`;
    river.svg.querySelector(".so-far").style.strokeDasharray = `${length} 99999`;
  }

  const resized = new ResizeObserver(function (entries) {
    entries.forEach(({ target }) => {
      if (target.isConnected) draw(target);
    });
  });

  function sync() {
    const stream = document.querySelector("[data-stream]");
    if (stream === (river?.stream || null)) return;
    resized.disconnect();
    river = null;
    if (!stream) return;
    draw(stream);
    resized.observe(stream);
  }

  document.addEventListener("DOMContentLoaded", function () {
    const surface = document.querySelector(".reader-surface");
    if (!surface) return;
    new MutationObserver(sync).observe(surface, { childList: true, subtree: true });
    document.fonts?.ready.then(() => river && draw(river.stream));
    sync();
  });
})();
