// Draws Orientation as a stream. The page is ordinary text. This measures where
// each pick and topic ended up, then draws the water past them and sets a stone
// beside each pick. The otter floats at the next one to read. The same stream goes
// on under a pick that's open, where the otter waits for the Reader to finish.
(function () {
  const svgns = "http://www.w3.org/2000/svg";
  const calm = window.matchMedia("(prefers-reduced-motion: reduce)");
  let river = null;
  let drift = null;
  // What the Reader last saw on the page and under a story, so only what changed
  // since then moves.
  const seen = { page: null, story: null };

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
    const heading = stream.querySelector(".stream-spring :is(h1, h2)");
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
        y: topWithin(stream, pick.querySelector(":is(h2, h3)")) + (wide ? 22 : 14)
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
    const glints = Math.round(lengths.at(-1) / (wide ? 120 : 90));
    for (let index = 0; index < glints; index += 1) {
      const glint = shape("glint", "M-7 -2q3.5 5 7 1.5t7 -1.5");
      const at = (index + 0.5) / glints;
      const size = (wide ? 1 : 0.5) * (0.8 + ((index * 7) % 5) / 10);
      const point = trunk.getPointAtLength(lengths.at(-1) * at);
      glint.style.setProperty("--along", `path("${d}")`);
      glint.style.setProperty("--at", `${at * 100}%`);
      glint.style.setProperty("--size", size);
      glint.dataset.y = point.y;
      svg.append(glint);
    }

    const next = picks.findIndex(pick => pick.classList.contains("is-next"));
    const fresh = river?.stream !== stream;
    river = {
      stream, svg, trunk, stops, lengths, picks, wide,
      home: next + 1,
      width: stream.offsetWidth,
      height: stream.offsetHeight
    };
    if (fresh) enliven();
    placeOtter(otterAt());
    stream.classList.add("is-drawn");
  }

  // The water behind the otter is the way the Reader has come.
  function placeOtter(length) {
    const point = river.trunk.getPointAtLength(length);
    const otter = river.stream.querySelector(".stream-otter");
    otter.style.left = `${point.x}px`;
    otter.style.top = `${point.y}px`;
    const ahead = river.trunk.getPointAtLength(length + 24);
    const lean = drift ? Math.max(-16, Math.min(16, (point.x - ahead.x) * 0.9)) : 0;
    otter.style.rotate = `${lean}deg`;
    river.svg.querySelector(".so-far").style.strokeDasharray = `${length} 99999`;
  }

  // Motion ------------------------------------------------------------------

  // The page may be measured again while the otter is on its way, so this goes
  // by time and not by the length of any one drawing.
  function otterAt() {
    if (isWaiting()) return 0;
    const home = river.lengths[river.home];
    if (!drift) return home;
    const t = Math.min(1, (performance.now() - drift.begun) / drift.time);
    if (t === 1) {
      drift = null;
      return home;
    }
    const eased = t < 0.5 ? 2 * t * t : 1 - (2 - 2 * t) ** 2 / 2;
    const start = river.lengths[drift.from];
    return start + (home - start) * eased;
  }

  function float() {
    if (!river || !drift) return;
    placeOtter(otterAt());
    if (drift) window.requestAnimationFrame(float);
    else ring(river.stops[river.home]);
  }

  function ring(at, delay = 0) {
    if (calm.matches || !river) return;
    [0, 170].forEach(function (later) {
      const circle = document.createElement("span");
      circle.className = "ring";
      circle.style.cssText =
        `left:${at.x}px;top:${at.y}px;animation-delay:${delay + later}ms`;
      circle.addEventListener("animationend", () => circle.remove());
      river.stream.append(circle);
    });
  }

  // A stone the Reader passed on goes skipping off downstream.
  async function skip(index) {
    const { stream, trunk, lengths, picks, wide } = river;
    const stone = picks[index].querySelector(".stone").cloneNode(true);
    stone.classList.replace("is-dismissed", "is-skipping");
    stream.append(stone);
    let length = lengths[index + 1];
    for (const [hop, distance] of [95, 75, 50].entries()) {
      const from = trunk.getPointAtLength(length);
      const to = trunk.getPointAtLength(length + distance);
      const lift = (32 - hop * 9) * (wide ? 1 : 0.4);
      await stone.animate(
        [0, 0.25, 0.5, 0.75, 1].map(t => ({
          left: `${from.x + (to.x - from.x) * t + Math.sin(Math.PI * t) * lift}px`,
          top: `${from.y + (to.y - from.y) * t}px`,
          transform: `translate(-50%, -50%) scale(${1 + Math.sin(Math.PI * t) * 0.35})` +
            ` rotate(${(hop + t) * 150}deg)`
        })),
        { duration: 330 - hop * 50, fill: "forwards" }
      ).finished;
      if (river?.stream !== stream) return;
      ring(to);
      length += distance;
    }
    await stone.animate({ opacity: 0 }, { duration: 200, fill: "forwards" }).finished;
    stone.remove();
  }

  // Picks the Reader hasn't seen yet: the water runs down the page, and each
  // stone drops in as it passes.
  function arrive() {
    const { stream, svg, picks, stops, lengths } = river;
    const total = lengths.at(-1);
    svg.animate(
      { clipPath: ["inset(-60px -60px 100% -60px)", "inset(-60px)"] },
      { duration: 1500, easing: "ease-out" }
    );
    stream.classList.add("is-arriving");
    picks.forEach(function (pick, index) {
      const at = Math.round(250 + (stops[index + 1].y / total) * 1100);
      pick.style.setProperty("--lands", `${at}ms`);
      if (pick.dataset.state === "open" && index + 1 !== river.home) {
        ring(stops[index + 1], at + 420);
      }
    });
  }

  const nowSeen = (picks, home) => ({
    revision: picks[0]?.dataset.revisionId || null,
    states: new Map(picks.map(pick => [pick.dataset.cardId, pick.dataset.state])),
    home
  });

  // The story that the stream goes on under, or null on the page of its own.
  const storyOver = element => element.closest("#stream-after")?.dataset.after || null;

  function look(picks, home, story) {
    const now = nowSeen(picks, home);
    if (!story) {
      const before = seen.page;
      seen.page = now;
      return before;
    }
    const before = seen.story?.story === story ? seen.story : null;
    seen.story = { ...now, story, waiting: before ? before.waiting : !calm.matches };
    // A pick that was passed on here doesn't go skipping off there as well.
    if (now.revision && seen.page?.revision !== now.revision) {
      seen.page = { ...now, states: new Map(now.states), home: 1 };
    } else if (seen.page) {
      now.states.forEach((state, card) => seen.page.states.set(card, state));
    }
    return before;
  }

  function enliven() {
    const story = storyOver(river.stream);
    const before = look(river.picks, river.home, story);
    drift = null;
    if (calm.matches) return;
    if (story && seen.story.waiting) return watchForReader();
    if (!before || before.revision !== nowSeen(river.picks).revision) {
      arrive();
      return;
    }
    setOff(Math.min(before.home, river.lengths.length - 1));
    river.picks.forEach(function (pick, index) {
      const was = before.states.get(pick.dataset.cardId);
      if (was === pick.dataset.state) return;
      pick.classList.add("is-settling");
      if (pick.dataset.state === "dismissed") skip(index);
    });
  }

  function setOff(from) {
    if (from === river.home) return;
    const span = Math.abs(river.lengths[river.home] - river.lengths[from]);
    drift = {
      from,
      begun: performance.now(),
      time: Math.min(2400, 900 + span * 1.6)
    };
    window.requestAnimationFrame(float);
  }

  // Under a story, the otter stays at the top of the stream until the Reader
  // gets there. Then it leads the way to the next pick.
  const isWaiting = () => Boolean(seen.story?.waiting && storyOver(river.stream));

  let watched = null;
  function watchForReader() {
    watched?.disconnect();
    watched = new IntersectionObserver(function (entries) {
      if (!entries.some(entry => entry.isIntersecting)) return;
      watched.disconnect();
      if (!river || !isWaiting()) return;
      seen.story.waiting = false;
      setOff(0);
    }, { root: river.stream.closest(".reader-scroll"), rootMargin: "0px 0px -20% 0px" });
    watched.observe(river.stream.querySelector(".stream-spring"));
  }

  // Pat the otter and it rolls over. It does nothing else.
  document.addEventListener("click", function (event) {
    const otter = event.target.closest?.(".stream-otter");
    if (!otter || calm.matches || otter.classList.contains("is-rolling")) return;
    otter.classList.add("is-rolling");
    otter.addEventListener(
      "animationend",
      () => otter.classList.remove("is-rolling"),
      { once: true }
    );
    if (river?.stream.contains(otter)) ring(river.stops[river.home], 250);
  });

  // A pick's title goes from the page to the top of the story.
  let opening = null;
  document.addEventListener("click", function (event) {
    const pick = event.target.closest?.(".orientation-step");
    if (!pick || !event.target.closest("button[onclick*='rillSelectEntry']")) return;
    const title = pick.querySelector(".orientation-read");
    const box = title.getBoundingClientRect();
    opening = {
      title: title.textContent.trim(),
      left: box.left,
      top: box.top,
      size: Number.parseFloat(getComputedStyle(title).fontSize),
      at: performance.now()
    };
  }, true);

  function openTitle() {
    const heading = opening && document.querySelector(".article-header h1");
    if (!heading) return;
    const from = opening;
    opening = null;
    if (
      calm.matches ||
      heading.textContent.trim() !== from.title ||
      performance.now() - from.at > 4000
    ) return;
    // The next pick is at the end of the last one, and its story starts at the top.
    const surface = heading.closest(".reader-scroll");
    surface.scrollTop = 0;
    const box = heading.getBoundingClientRect();
    const scale = from.size / Number.parseFloat(getComputedStyle(heading).fontSize);
    const timing = { duration: 480, easing: "cubic-bezier(0.45, 0.05, 0.25, 1)" };
    heading.animate(
      [
        {
          transformOrigin: "0 0",
          transform: `translate(${from.left - box.left}px, ${from.top - box.top}px) scale(${scale})`
        },
        { transformOrigin: "0 0", transform: "none" }
      ],
      timing
    );
    // The story's text comes in once the title is out of its way.
    surface.classList.add("is-opening");
    window.setTimeout(() => surface.classList.remove("is-opening"), 1200);
  }

  // Titles drift by while Rill looks. They can be stopped.
  window.rillPauseDrift = function (button) {
    const paused = document.querySelector(".orientation-drift").classList.toggle("is-paused");
    button.textContent = paused ? "Resume the titles" : "Pause the titles";
  };

  const resized = new ResizeObserver(function (entries) {
    entries.forEach(({ target }) => {
      if (
        !target.isConnected ||
        (river?.stream === target &&
          river.width === target.offsetWidth &&
          river.height === target.offsetHeight)
      ) return;
      draw(target);
    });
  });

  function sync() {
    openTitle();
    const stream = document.querySelector("[data-stream]");
    if (stream === (river?.stream || null)) return;
    resized.disconnect();
    river = null;
    drift = null;
    if (!stream) {
      // Undo on the finished page brings the stream back with the otter at its end.
      const finished = Array.from(document.querySelectorAll(".orientation-step"));
      if (finished.length) look(finished, Infinity, storyOver(finished[0]));
      return;
    }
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
