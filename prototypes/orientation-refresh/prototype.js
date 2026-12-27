// PROTOTYPE. All state is in memory and resets when the page reloads.
const FLOAT = "../../inst/app/www/rill-otter-reading.png";
const FACE = "../../inst/app/www/rill-otter-mark.png";
const CHOOSING = "otter-choosing.png";

const VARIANTS = { A: "The stream", B: "One at a time", C: "Everything at once" };
const SCREENS = {
  start: "Turn on",
  looking: "Looking",
  choose: "Choose",
  read: "Reading",
  done: "Finished",
  quiet: "Quiet day",
  trouble: "Trouble",
};
const WORDS = ["none", "one", "two", "three"];

const query = new URLSearchParams(location.search);
const LETTERS = { o: "open", r: "read", p: "passed" };
const S = {
  variant: VARIANTS[query.get("variant")] ? query.get("variant") : "A",
  screen: SCREENS[query.get("screen")] ? query.get("screen") : "choose",
  picks: (query.get("picks") || "ooo").split("").map((l) => LETTERS[l]),
  cur: Number(query.get("cur") || 0),
  deck: 0,
  saved: new Set(),
  rating: null,
  queue: query.has("queue"),
  dark: query.has("theme")
    ? query.get("theme") === "dark"
    : matchMedia("(prefers-color-scheme: dark)").matches,
  phone: query.get("device") === "phone",
  fresh: true,
  otterAt: 0,
  lit: query.has("lit"),
};
const still =
  query.has("still") || matchMedia("(prefers-reduced-motion: reduce)").matches;
document.documentElement.classList.toggle("still", query.has("still"));
document.body.classList.toggle("bare", query.has("bare"));

const $ = (selector, root = document) => root.querySelector(selector);
const $$ = (selector, root = document) => [...root.querySelectorAll(selector)];
const pane = $("#pane");
const ico = (name) => `<span class="ico" aria-hidden="true">${ICONS[name]}</span>`;
const topicTotal = TOPICS.reduce((n, t) => n + t.stories.length, 0);
const nextOpen = () => S.picks.indexOf("open");
const count = (status) => S.picks.filter((p) => p === status).length;
const unread = () => UNREAD - count("read");
const wait = (ms) => new Promise((done) => setTimeout(done, still ? 0 : ms));

/* Pieces ------------------------------------------------------------------ */

const source = (p) => `
  <p class="src">
    <span class="mark-src" style="--h:${p.hue}" aria-hidden="true">${p.source
      .replace("The ", "")
      .split(" ")
      .map((w) => w[0])
      .join("")
      .slice(0, 2)}</span>
    <b>${p.source}</b><span>${p.when}</span><span>${p.minutes} min read</span>
  </p>`;

const passage = (p, i, go = "Start from this passage") => `
  <button class="passage" data-do="open" data-i="${i}" data-from="passage">
    <mark>${/[“”]/.test(p.passage) ? p.passage : `“${p.passage}”`}</mark><br />
    <span class="go">${go} ${ico("arrow-right")}</span>
  </button>`;

const rill = (p, label = "Rill’s note") => `
  <div class="rill">
    <img src="${FACE}" alt="" />
    <p><span class="who">${label}</span><b>${p.why}</b> ${p.note}</p>
  </div>`;

const title = (p, i) =>
  `<h2><button class="title" data-do="open" data-i="${i}" data-from="title">${p.title}</button></h2>`;

const actions = (i, main) => `
  <div class="acts">
    <button class="btn ${main ? "main" : ""}" data-do="open" data-i="${i}" data-from="title">Read</button>
    <button class="quiet ${S.saved.has(i) ? "saved" : ""}" data-do="save" data-i="${i}">
      ${ico("bookmark")}${S.saved.has(i) ? "Saved" : "Save"}</button>
    <button class="quiet" data-do="pass" data-i="${i}" aria-label="Not for me: ${PICKS[i].title}">Not for me</button>
  </div>`;

const basis = () => `
  <p class="lede">Three picks from your ${CHECKED_COUNT} newest unread stories, checked at ${CHECKED}.</p>`;

const ROCKS = [
  "M5 17C4 9 12 4 21 4s17 5 16 13-8 12-18 12S6 25 5 17Z",
  "M4 18C4 11 9 6 18 5s19 3 19 11-6 13-17 13S4 25 4 18Z",
  "M6 15C8 7 15 3 24 5s14 8 12 15-10 10-18 9S4 22 6 15Z",
];
const stoneArt = (i) => `
  <svg viewBox="0 0 42 34"><path class="rock" d="${ROCKS[i % 3]}" />
    <path class="fleck" d="M13 13q4-3 8-2M25 22q4 0 6-3" />
    <path class="tick" d="M14 17l5 5 9-10" /></svg>`;

const topicsList = () => `
  <ul>${TOPICS.map(
    (t) => `<li><b>${t.stories.length}</b><span>
      <button class="link" data-do="queue">${t.name}</button><br />${t.note}</span></li>`
  ).join("")}</ul>`;

/* Screens ----------------------------------------------------------------- */

const VIEWS = {
  A: () => `
    <div class="wrap">
      <div class="stream" data-stream>
        <svg class="river" aria-hidden="true"></svg>
        <header class="a-head" data-spring>
          <h1>${QUESTION}</h1>
          ${basis()}
        </header>
        ${PICKS.map((p, i) => {
          if (S.picks[i] === "open") {
            return `<article class="pick" data-pick="${i}">
              ${source(p)}${title(p, i)}${passage(p, i)}${rill(p)}
              ${actions(i, i === nextOpen())}</article>`;
          }
          return `<article class="pick small gone" data-pick="${i}">
            <p class="src">${
              S.picks[i] === "read"
                ? "<span>Read</span>"
                : `<span>Not for me</span><button class="link" data-do="undo" data-i="${i}">Undo</button>`
            }</p>${title(p, i)}</article>`;
        }).join("")}
        <section class="topics" data-topics>
          <h2>More in your unread</h2>
          <p class="lede">Rill sorted these by title and opening lines.</p>
          ${TOPICS.map(
            (t) => `<div class="topic" data-topic="${t.stories.length}">
              <button data-do="queue">${t.name}<span class="sr">, ${t.stories.length} stories</span></button>
              <p>${t.note}</p></div>`
          ).join("")}
          <p class="sum"><span>${LOOSE.length} more fit no topic, and ${
            UNREAD - CHECKED_COUNT
          } older stories weren’t checked.</span>
            <button class="link" data-do="queue">Browse all ${unread()} unread</button></p>
        </section>
      </div>
    </div>`,

  B: () => {
    const p = PICKS[S.deck];
    const left = PICKS.length - S.deck - 1;
    return `
    <div class="b">
      <div class="b-left">
        <div><h1 class="big">${QUESTION}</h1></div>
        <div class="lede">${basis()}</div>
        <img src="${CHOOSING}" alt="" />
      </div>
      <div class="b-right">
        <div class="deck">
          ${left > 1 ? '<div class="under" style="--tilt:4.5deg;--dx:14px"></div>' : ""}
          ${left > 0 ? '<div class="under" style="--tilt:2.2deg;--dx:7px"></div>' : ""}
          <article class="sheet deal">
            ${passage(p, S.deck)}
            <div>${source(p)}${title(p, S.deck)}</div>
          </article>
        </div>
        ${rill(p)}
        <div class="acts">
          ${actions(S.deck, true)}
          <div class="dots" role="group" aria-label="Picks">${PICKS.map(
            (q, i) => `<button class="${i === S.deck ? "on" : ""} ${S.picks[i]}"
              data-do="deck" data-i="${i}" aria-label="Pick: ${q.title}"><i></i></button>`
          ).join("")}</div>
        </div>
      </div>
      <p class="b-foot"><span>${topicTotal} more in five topics</span>
        <button class="link" data-do="queue">Browse all ${unread()} unread</button></p>
    </div>`;
  },

  C: () => `
    <div class="c">
      <header><h1 class="big">${QUESTION}</h1>${basis()}</header>
      <div class="slips">${PICKS.map(
        (p, i) => `<article class="slip ${S.picks[i] === "open" ? "" : "dim"}">
          ${source(p)}${title(p, i)}${passage(p, i)}${rill(p)}
          ${
            S.picks[i] === "open"
              ? actions(i, true)
              : `<div class="acts"><span class="lede">${
                  S.picks[i] === "read" ? "Read" : "Not for me"
                }</span><button class="link" data-do="undo" data-i="${i}">Undo</button></div>`
          }</article>`
      ).join("")}</div>
      <div class="field">${[...TOPICS, { name: "On their own", stories: LOOSE }]
        .map(
          (t) => `<section><h3>${t.name}<span>${t.stories.length}</span></h3>
            ${t.stories.map((s) => `<button>${s}</button>`).join("")}</section>`
        )
        .join("")}</div>
      <p class="lede">${UNREAD - CHECKED_COUNT} older stories weren’t checked.
        <button class="link" data-do="queue">Browse all ${unread()} unread</button></p>
    </div>`,
};

const PAGES = {
  choose: () => VIEWS[S.variant](),

  trouble: () => `
    <div class="wrap" style="padding-bottom:0"><div class="notice" role="status">
      <p><b>Rill couldn’t finish checking your 4 newest stories.</b>
        These are still the picks from ${CHECKED}.</p>
      <button class="btn" data-do="again">Try again</button>
      <button class="link">What went wrong</button>
    </div></div>${VIEWS[S.variant]()}`,

  start: () => `
    <div class="start">
      <img src="${CHOOSING}" alt="" />
      <div>
        <h1 class="big">Let Rill suggest what to read next</h1>
        <p class="say">Rill looks through your newest unread stories, picks up to
          three, and shows you the passage behind each one. You decide what’s worth
          your time.</p>
        <div class="split">
          <section><h2>Goes to OpenAI</h2>The text of up to ${CHECKED_COUNT} of your
            newest unread stories, each time the picks update. That also tells OpenAI
            you haven’t read them.</section>
          <section><h2>Stays in Rill</h2>The rest of your Library, your reading
            history, Reader Memory and any credentials.</section>
        </div>
        <p class="fine">OpenAI runs outside this Rill installation, so Rill can’t
          control whether it keeps or trains on this text. Your agreement with OpenAI
          does. <button class="link">Read OpenAI’s data policy</button></p>
        <div class="acts">
          <button class="btn main" data-do="again">Turn on with OpenAI</button>
          <button class="quiet" data-do="queue">Not now</button>
        </div>
      </div>
    </div>`,

  looking: () => {
    const titles = [
      ...PICKS.map((p) => p.title),
      ...TOPICS.flatMap((t) => t.stories),
      ...LOOSE,
    ];
    const mixed = titles.map((_, i) => titles[(i * 11) % titles.length]);
    const list = mixed.map((t) => `<li>${t}</li>`).join("");
    return `
    <div class="wrap">
      <div class="stream" data-stream>
        <svg class="river" aria-hidden="true"></svg>
        <header data-spring class="a-head" style="padding-bottom:0" role="status">
          <h1 style="max-width:18ch">Looking through ${CHECKED_COUNT} unread stories</h1>
          <p class="lede">This can take up to three minutes. Read something else, and
            the picks will be here when you’re back.</p>
        </header>
        <div class="drift" aria-hidden="true"><ul>${list}${list}</ul></div>
        <div data-mouth class="acts">
          <button class="btn" data-do="queue">Browse unread stories</button>
          <span class="lede">Checking with OpenAI.</span>
        </div>
      </div>
    </div>`;
  },

  read: () => {
    const p = PICKS[S.cur];
    const next = nextOpen();
    const text = p.body
      .map(
        (t) =>
          `<p>${t.replace(/{{(.*)}}/, `<span class="lit ${S.lit ? "on" : ""}">$1</span>`)}</p>`
      )
      .join("");
    return `
    <div class="reading">
      <div class="tools">
        <button class="quiet" data-do="back">${ico("arrow-left")}Orientation</button>
        <div class="thread">
          <div class="mini" role="img" aria-label="Pick ${S.cur + 1} of three">
            <svg viewBox="0 0 230 36"><path class="water" d="${MINI}" /><path class="filled" d="${MINI}" />
              ${MINI_X.map((x, i) => `<circle class="${S.picks[i]}" cx="${x}" cy="18" r="6.5" />`).join("")}</svg>
            <img src="${FLOAT}" alt="" />
          </div>
        </div>
        <button class="quiet wide">${ico("circle")}Mark unread</button>
        <button class="quiet wide">${ico("star")}Star</button>
        <button class="quiet wide">${ico("bookmark")}Save</button>
        <button class="btn main" style="min-height:2.25rem">${ico("chat-left-text")}<span class="wide" aria-hidden="true">Ask Rill</span><span class="sr">Ask Rill</span></button>
      </div>
      <div class="scroll">
        <article class="article">
          ${source(p)}
          <h1 class="story">${p.title}</h1>
          <div class="whybar">${rill(p, "Why Rill picked this")}
            <button class="link" data-do="show">Go to the passage</button></div>
          <div class="text">${text}</div>
          <aside class="aside">${rill(p, "Why Rill picked this")}
            <button class="link" data-do="show">${S.lit ? "Clear the marker" : "Mark the passage"}</button></aside>
          ${
            next >= 0
              ? `<button class="next" data-do="open" data-i="${next}" data-from="title">
                  <img src="${FLOAT}" alt="" />
                  <span><small>Next pick · ${PICKS[next].minutes} min read</small>
                    <strong>${PICKS[next].title}</strong></span>${ico("arrow-right")}</button>`
              : `<button class="next" data-do="back">
                  <img src="${FLOAT}" alt="" />
                  <span><small>That was the last pick</small>
                    <strong>Finish up</strong></span>${ico("arrow-right")}</button>`
          }
          <div class="after"><button class="link" data-do="back">Back to Orientation</button>
            <button class="link" data-do="queue">Browse all ${unread()} unread</button></div>
        </article>
      </div>
    </div>`;
  },

  done: () => {
    const read = count("read");
    const passed = count("passed");
    const story =
      read === 3
        ? "You read all three."
        : read
          ? `You read ${WORDS[read]} and passed on ${WORDS[3 - read]}.`
          : "You passed on all three.";
    return `
    <div class="rest">
      ${lagoon(true)}
      <h1 class="big">${read ? "That’s all of them" : "None of those, then"}</h1>
      <p class="lede">${story} <button class="link" data-do="revisit">See the picks again</button></p>
      <div class="rate"><p>Was this Orientation helpful?</p>
        <button class="btn ${S.rating === "yes" ? "on" : ""}" data-do="rate" data-v="yes">Helpful</button>
        <button class="btn ${S.rating === "no" ? "on" : ""}" data-do="rate" data-v="no">Not helpful</button>
        ${S.rating ? '<span class="lede" role="status">Saved privately. <button class="link">Add a comment</button></span>' : ""}
      </div>
      <section class="leftover"><h2>If you want to keep reading</h2>${topicsList()}
        <p>Rill looks again after three new stories arrive, or
          <button class="link" data-do="again">look again now</button>.</p></section>
    </div>`;
  },

  quiet: () => `
    <div class="rest">
      ${lagoon(false)}
      <h1 class="big">Nothing stands out</h1>
      <p class="lede">Rill checked your ${CHECKED_COUNT} newest unread stories at ${CHECKED}
        and didn’t pick any.</p>
      <section class="leftover" style="margin-top:2rem"><h2>What’s in your unread</h2>${topicsList()}
        <p><button class="link" data-do="queue">Browse all ${UNREAD} unread</button></p></section>
    </div>`,
};

const lagoon = (stones) => `
  <div class="lagoon arrive">
    <svg viewBox="0 0 300 170" aria-hidden="true">
      <ellipse class="a" cx="150" cy="104" rx="146" ry="60" />
      <ellipse class="bb" cx="150" cy="104" rx="118" ry="45" />
      <ellipse class="r" cx="150" cy="104" rx="98" ry="34" />
      <ellipse class="r" cx="150" cy="104" rx="130" ry="51" style="animation-direction:reverse" />
    </svg>
    <button class="otter" data-do="roll" aria-label="Pat the otter"><img src="${FLOAT}" alt="" /></button>
    ${
      stones
        ? S.picks
            .map((s, i) =>
              s === "read"
                ? `<span class="stone read" style="left:${[13, 84, 90][i]}%;top:${[68, 82, 56][i]}%">${stoneArt(i)}</span>`
                : ""
            )
            .join("")
        : ""
    }
  </div>`;

/* The river --------------------------------------------------------------- */

const MINI = "M4 20Q17 8 30 18T72 18T115 18T158 18T200 18T226 18";
const MINI_X = [30, 115, 200];
let river = null;

const bend = (p, q) => {
  const h = (q.y - p.y) * 0.5;
  return `C${p.x} ${p.y + h} ${q.x} ${q.y - h} ${q.x} ${q.y}`;
};

function lengthOf(d) {
  const path = document.createElementNS("http://www.w3.org/2000/svg", "path");
  path.setAttribute("d", d);
  return path.getTotalLength();
}

// The outline of the water, a little wider here and narrower there.
function outline(path, width, sway, phase) {
  const total = path.getTotalLength();
  const steps = Math.max(8, Math.round(total / 14));
  const left = [];
  const right = [];
  for (let i = 0; i <= steps; i += 1) {
    const at = (total * i) / steps;
    const p = path.getPointAtLength(at);
    const q = path.getPointAtLength(Math.min(total, at + 1));
    const o = path.getPointAtLength(Math.max(0, at - 1));
    const run = Math.hypot(q.x - o.x, q.y - o.y) || 1;
    const nx = -(q.y - o.y) / run;
    const ny = (q.x - o.x) / run;
    const taper = Math.min(1, 0.35 + at / 70, 0.42 + (total - at) / 150);
    const half = (width / 2) * taper;
    const l = half * (1 + sway * Math.sin(at / 47 + phase) + sway * 0.5 * Math.sin(at / 19));
    const r = half * (1 + sway * Math.sin(at / 38 + phase + 2) + sway * 0.5 * Math.sin(at / 23 + 1));
    left.push([p.x + nx * l, p.y + ny * l]);
    right.unshift([p.x - nx * r, p.y - ny * r]);
  }
  const ring = [...left, ...right];
  const middle = (a, b) => `${(a[0] + b[0]) / 2} ${(a[1] + b[1]) / 2}`;
  return `M${middle(ring.at(-1), ring[0])}${ring
    .map((p, i) => `Q${p[0]} ${p[1]} ${middle(p, ring[(i + 1) % ring.length])}`)
    .join("")}Z`;
}

function drawRiver() {
  const stream = $("[data-stream]");
  if (!stream) return (river = null);
  const box = stream.getBoundingClientRect();
  const bed = parseFloat(getComputedStyle(stream).gridTemplateColumns);
  const wide = bed > 100;
  const top = (el) => el.getBoundingClientRect().top - box.top;
  const spring = $("[data-spring] h1", stream);
  const stops = [{ x: bed * 0.5, y: top(spring) + (wide ? 26 : 16) + ($("[data-mouth]", stream) ? (wide ? 46 : 18) : 0) }];
  $$("[data-pick]", stream).forEach((el, i) => {
    const heading = $("h2", el);
    stops.push({
      x: bed * (wide ? [0.64, 0.36, 0.62][i] : [0.56, 0.44, 0.55][i]),
      y: top(heading) + (wide ? 22 : 14),
    });
  });
  const topics = $("[data-topics]", stream);
  const mouth = $("[data-mouth]", stream);
  stops.push(
    topics
      ? { x: bed * (wide ? 0.36 : 0.3), y: top($("h2", topics)) + 14 }
      : { x: bed * 0.42, y: top(mouth) + 20 }
  );

  let trunk = `M${stops[0].x} ${stops[0].y}`;
  const lengths = [0];
  stops.slice(1).forEach((q, i) => {
    const p = stops[i];
    if (q.y - p.y > 190) {
      const swing = bed * 0.2 * (i % 2 ? 1 : -1);
      const mid = { x: (p.x + q.x) / 2 + swing, y: (p.y + q.y) / 2 };
      trunk += bend(p, mid) + bend(mid, q);
    } else {
      trunk += bend(p, q);
    }
    lengths.push(lengthOf(trunk));
  });

  const end = stops.at(-1);
  const pools = [];
  const forks = $$("[data-topic]", stream).map((el) => {
    const n = Number(el.dataset.topic);
    const size = (wide ? 24 : 15) + Math.sqrt(n) * (wide ? 9 : 6);
    const at = { x: bed - size / 2 + (wide ? 4 : 2), y: top($("button", el)) + 13 };
    pools.push({ n, size, ...at });
    const drop = (at.y - end.y) * 0.82;
    return {
      n,
      d: `M${end.x} ${end.y}C${end.x} ${end.y + drop} ${end.x + 4} ${at.y} ${at.x} ${at.y}`,
    };
  });

  const svg = $(".river", stream);
  const w = wide ? 25 : 11;
  const ripples = Math.round(lengths.at(-1) / (wide ? 120 : 90));
  svg.innerHTML = `<path class="trunk" d="${trunk}" />`;
  const spine = $(".trunk", svg);
  svg.insertAdjacentHTML(
    "beforeend",
    `${forks.map((f) => `<path class="fork bank" d="${f.d}" stroke-width="${w * 0.45 + f.n * (wide ? 1.9 : 0.9)}" />`).join("")}
    <path class="bed-bank" d="${outline(spine, w * 1.95, 0.16, 1.3)}" />
    ${forks.map((f) => `<path class="fork water" d="${f.d}" stroke-width="${(wide ? 2 : 1) + f.n * (wide ? 1.15 : 0.6)}" />`).join("")}
    <path class="bed-water" d="${outline(spine, w, 0.26, 0)}" />
    <mask id="so-far" maskUnits="userSpaceOnUse" x="-50" y="-50" width="${bed + 100}" height="99999">
      <path class="so-far" d="${trunk}" fill="none" stroke="#fff" stroke-linecap="round" stroke-width="${w * 2}" /></mask>
    <path class="bed-filled" d="${outline(spine, w, 0.26, 0)}" mask="url(#so-far)" />
    ${Array.from({ length: ripples }, (_, i) => {
      const at = (i + 0.5) / ripples;
      const size = (wide ? 1 : 0.5) * (0.8 + ((i * 7) % 5) / 10);
      const side = (wide ? 3 : 1) * ((i % 3) - 1);
      return `<g class="ripple" style="offset-path:path('${trunk}');--rest:${at * 100}%;--start:${-at * 38}s">
        <path transform="translate(${side} 0) scale(${size})" d="M-7 -2q3.5 5 7 1.5t7 -1.5" /></g>`;
    }).join("")}`
  );

  $$(".stone, .otter, .pool", stream).forEach((el) => el.remove());
  const next = nextOpen();
  const picks = $$("[data-pick]", stream);
  picks.forEach((_, i) => {
    const stone = document.createElement("span");
    const here = i === next;
    stone.className = `stone ${S.picks[i]} ${here ? "here" : ""}`;
    stone.style.left = `${stops[i + 1].x}px`;
    stone.style.top = `${stops[i + 1].y}px`;
    stone.innerHTML = stoneArt(i);
    stream.append(stone);
  });
  pools.forEach((p) => {
    const pool = document.createElement("span");
    pool.className = "pool";
    pool.setAttribute("aria-hidden", "true");
    pool.style.cssText = `left:${p.x}px;top:${p.y}px;width:${p.size}px;height:${p.size * 0.86}px`;
    pool.textContent = p.n;
    stream.append(pool);
  });
  const otter = document.createElement("button");
  otter.className = "otter";
  otter.dataset.do = "roll";
  otter.setAttribute("aria-label", "Pat the otter");
  otter.innerHTML = `<img src="${FLOAT}" alt="" />`;
  stream.append(otter);

  const place = (length) => {
    const path = $(".trunk", svg);
    const at = path.getPointAtLength(length);
    const ahead = path.getPointAtLength(length + 24);
    const turn = Math.max(-16, Math.min(16, (at.x - ahead.x) * 0.9));
    otter.style.left = `${at.x}px`;
    otter.style.top = `${at.y}px`;
    otter.style.rotate = `${river.moving ? turn : 0}deg`;
    $(".so-far", svg).setAttribute("stroke-dasharray", `${length} 99999`);
  };
  const home = picks.length ? (next < 0 ? picks.length + 1 : next + 1) : 0;
  river = { stream, svg, stops, lengths, place, home, moving: false };
  place(lengths[home]);
}

function ripple(at, delay = 0) {
  if (still || !river) return;
  [0, 170].forEach((extra) => {
    const ring = document.createElement("span");
    ring.className = "ring";
    ring.style.cssText = `left:${at.x}px;top:${at.y}px;--at:${delay + extra}ms`;
    river.stream.append(ring);
    setTimeout(() => ring.remove(), delay + extra + 1200);
  });
}

// The otter follows the water from where it was to where the Reader is now.
function drift(from) {
  if (still || !river || from === river.home) return;
  const { lengths, place, home, stops } = river;
  const start = lengths[from];
  const span = lengths[home] - start;
  const time = Math.min(2400, 900 + Math.abs(span) * 1.6);
  const begun = performance.now();
  const mine = river;
  mine.moving = true;
  place(start);
  const step = (now) => {
    if (river !== mine) return;
    const t = Math.min(1, (now - begun) / time);
    const eased = t < 0.5 ? 2 * t * t : 1 - (-2 * t + 2) ** 2 / 2;
    if (t === 1) mine.moving = false;
    place(start + span * eased);
    if (t < 1) requestAnimationFrame(step);
    else ripple(stops[home]);
  };
  requestAnimationFrame(step);
}

// A new set arrives: the water runs, then each stone drops in.
function arrive() {
  if (still || !river) return;
  const total = river.lengths.at(-1);
  river.svg.animate(
    [{ clipPath: "inset(-60px -60px 100% -60px)" }, { clipPath: "inset(-60px -60px -60px -60px)" }],
    { duration: 1500, easing: "ease-out" }
  );
  $$(".stone:not(.here)", river.stream).forEach((stone, i) => {
    const y = parseFloat(stone.style.top);
    const at = 250 + (y / total) * 1100;
    stone.style.setProperty("--at", `${at}ms`);
    stone.classList.add("land");
    ripple({ x: parseFloat(stone.style.left), y }, at + 420);
  });
}

// "Not for me" skips the stone off downstream.
async function skipStone(i) {
  if (still || !river) return;
  const { lengths, svg, stream } = river;
  const path = $(".trunk", svg);
  const stone = $$(".stone", stream)[i];
  if (stone) stone.style.visibility = "hidden";
  const flying = document.createElement("span");
  flying.className = "skipper stone";
  flying.innerHTML = stoneArt(i);
  stream.append(flying);
  const hops = [95, 75, 50];
  const time = 330;
  let length = lengths[i + 1];
  for (const [n, hop] of hops.entries()) {
    const a = path.getPointAtLength(length);
    const b = path.getPointAtLength(length + hop);
    const lift = 46 - n * 13;
    await flying.animate(
      [0, 0.25, 0.5, 0.75, 1].map((t) => ({
        left: `${a.x + (b.x - a.x) * t + Math.sin(Math.PI * t) * lift * 0.7}px`,
        top: `${a.y + (b.y - a.y) * t}px`,
        transform: `translate(-50%, -50%) scale(${1 + Math.sin(Math.PI * t) * 0.35}) rotate(${(n + t) * 150}deg)`,
      })),
      { duration: time - n * 50, fill: "forwards" }
    ).finished;
    ripple(b);
    length += hop;
  }
  await flying.animate(
    [{ opacity: 1 }, { opacity: 0, transform: "translate(-50%, -50%) scale(0.4)" }],
    { duration: 220, fill: "forwards" }
  ).finished;
}

/* Reading ----------------------------------------------------------------- */

function setUpReading() {
  const scroll = $(".scroll");
  if (!scroll) return;
  const path = $(".mini .filled");
  const total = path.getTotalLength();
  const lengthAt = (x) => {
    let low = 0;
    let high = total;
    while (high - low > 0.5) {
      const middle = (low + high) / 2;
      if (path.getPointAtLength(middle).x < x) low = middle;
      else high = middle;
    }
    return low;
  };
  const start = lengthAt(MINI_X[S.cur]);
  const end = S.cur < 2 ? lengthAt(MINI_X[S.cur + 1]) - 14 : total;
  const box = $(".mini");
  const float = () => {
    const room = scroll.scrollHeight - scroll.clientHeight;
    const length = start + (end - start) * (room > 0 ? scroll.scrollTop / room : 0);
    const at = path.getPointAtLength(length);
    path.setAttribute("stroke-dasharray", `${length} 999`);
    const scale = box.clientWidth / 230;
    Object.assign($(".mini img").style, {
      left: `${at.x * scale}px`,
      top: `${18 + (at.y - 18) * scale}px`,
    });
  };
  scroll.addEventListener("scroll", float, { passive: true });
  float();

  const lit = $(".lit");
  const article = $(".article");
  $(".aside").style.top =
    `${lit.getBoundingClientRect().top - article.getBoundingClientRect().top}px`;
  if (S.lit) toPassage(true);
}

function toPassage(jump) {
  const lit = $(".lit");
  const scroll = $(".scroll");
  const target =
    lit.getBoundingClientRect().top - scroll.getBoundingClientRect().top - 190;
  scroll.scrollBy({ top: target, behavior: still || jump ? "auto" : "smooth" });
}

/* Moving between screens -------------------------------------------------- */

function chrome() {
  document.documentElement.dataset.theme = S.dark ? "dark" : "light";
  document.body.classList.toggle("phone", S.phone);
  const nav = (name, icon, on, n = "") =>
    `<button class="nav ${on ? "on" : ""}" ${name === "Orientation" ? 'data-do="home"' : 'data-do="queue"'}>
      ${ico(icon)}${name}${n && `<b>${n}</b>`}</button>`;
  $("#side").innerHTML = `
    <div class="brand"><img src="${FACE}" alt="" />Rill</div>
    ${nav("Orientation", "compass", !S.queue)}
    ${nav("Unread", "inbox", S.queue, unread())}
    ${nav("All stories", "archive")}${nav("Starred", "star")}
    ${nav("Saved", "bookmark", false, S.saved.size || "")}
    ${nav("Today", "calendar-day")}${nav("This week", "calendar-week")}
    <h2>Feeds</h2>
    ${["Bench Work", "Curb & Corner", "Harbor Almanac", "Low Volume", "Rowwise", "Small Systems", "The Long Kitchen", "Tidewater Notes"].map((f) => nav(f, "chevron-right")).join("")}
    <footer>${nav("Manage feeds", "plus-lg")}</footer>`;

  $("#queue").hidden = !S.queue;
  $("#queue").innerHTML = `
    <header><strong>Unread</strong><span>${unread()}</span>
      <button class="quiet" data-do="queue" aria-label="Close the queue">${ico("x-lg")}</button></header>
    ${[
      ...PICKS.map((p) => [p.source, p.title]),
      ...TOPICS.flatMap((t) => t.stories.map((s) => [t.sources.split(" · ")[0], s])),
    ]
      .map(([from, name]) => `<div class="qrow"><small>${from}</small><p>${name}</p></div>`)
      .join("")}`;

  $("#tabs").innerHTML = [
    ["Orientation", "compass", "home", !S.queue],
    ["Stories", "inbox", "queue", S.queue],
    ["Saved", "bookmark", "", false],
    ["Library", "collection", "", false],
  ]
    .map(
      ([name, icon, act, on]) =>
        `<button class="${on ? "on" : ""}" data-do="${act}">${ico(icon)}${name}</button>`
    )
    .join("");

  $("#proto").innerHTML = `
    <button data-proto="variant" data-v="-1" aria-label="Previous variant">←</button>
    <button data-proto="variant" data-v="1">${S.variant} · ${VARIANTS[S.variant]}</button>
    <button data-proto="variant" data-v="1" aria-label="Next variant">→</button><i></i>
    ${Object.entries(SCREENS)
      .map(
        ([key, name]) =>
          `<button class="${key === S.screen ? "on" : ""}" data-proto="screen" data-v="${key}">${name}</button>`
      )
      .join("")}<i></i>
    <button class="${S.phone ? "on" : ""}" data-proto="phone">Phone</button>
    <button class="${S.dark ? "on" : ""}" data-proto="dark">Dark</button>
    <button data-proto="reset">Reset</button>`;
}

let lookingTimer;

function render({ keepScroll = false } = {}) {
  const scrolled = pane.scrollTop;
  chrome();
  pane.innerHTML = PAGES[S.screen]();
  pane.scrollTop = keepScroll ? scrolled : 0;
  drawRiver();
  setUpReading();
  clearTimeout(lookingTimer);
  if (S.screen === "looking" && !query.has("bare")) {
    lookingTimer = setTimeout(() => {
      Object.assign(S, { picks: ["open", "open", "open"], fresh: true, otterAt: 0, rating: null });
      go("choose");
    }, 5200);
  }
  if (river && river.home > 0) {
    if (S.fresh) arrive();
    drift(S.fresh ? 0 : S.otterAt);
    S.otterAt = river.home;
    S.fresh = false;
  }
  try {
    const url = new URL(location.href);
    url.searchParams.set("variant", S.variant);
    url.searchParams.set("screen", S.screen);
    history.replaceState(null, "", url);
  } catch {
    // Some browsers refuse this for a page opened from disk.
  }
}

function go(screen, options) {
  S.screen = screen;
  if (screen === "choose") S.deck = Math.max(0, nextOpen());
  render(options);
}

function morph(from, change) {
  if (still || !document.startViewTransition) return change();
  if (from) from.style.viewTransitionName = "story";
  const moving = document.startViewTransition(() => {
    change();
    const to = $(".story");
    if (from && to) to.style.viewTransitionName = "story";
  });
  moving.finished.then(() => {
    const to = $(".story");
    if (to) to.style.viewTransitionName = "";
  });
}

const settle = () => go(nextOpen() < 0 ? "done" : "choose");

const ACTS = {
  open(button) {
    const i = Number(button.dataset.i);
    const card = button.closest(".pick, .sheet, .slip, .b-right");
    const heading = card ? $(".title", card) : $("strong", button);
    morph(heading, () => {
      S.cur = i;
      S.picks[i] = "read";
      S.lit = button.dataset.from === "passage";
      go("read");
    });
  },
  async pass(button) {
    const i = Number(button.dataset.i);
    if (S.variant === "B") {
      const sheet = $(".sheet");
      sheet?.classList.remove("deal");
      sheet?.classList.add("toss");
      await wait(360);
    } else if (S.variant === "A") {
      await skipStone(i);
    }
    S.picks[i] = "passed";
    if (nextOpen() < 0) return go("done");
    go(S.screen === "trouble" ? "trouble" : "choose", { keepScroll: true });
  },
  undo(button) {
    S.picks[Number(button.dataset.i)] = "open";
    render({ keepScroll: true });
  },
  save(button) {
    const i = Number(button.dataset.i);
    S.saved.has(i) ? S.saved.delete(i) : S.saved.add(i);
    button.classList.toggle("saved", S.saved.has(i));
    button.lastChild.textContent = S.saved.has(i) ? "Saved" : "Save";
  },
  deck(button) {
    S.deck = Number(button.dataset.i);
    render();
  },
  back: () => morph(null, settle),
  home() {
    S.queue = false;
    settle();
  },
  revisit: () => go("choose"),
  again: () => go("looking"),
  queue() {
    S.queue = !S.queue;
    chrome();
    requestAnimationFrame(drawRiver);
  },
  show(button) {
    S.lit = button.closest(".whybar") ? true : !S.lit;
    $(".lit").classList.toggle("on", S.lit);
    $(".aside .link").textContent = S.lit ? "Clear the marker" : "Mark the passage";
    if (S.lit) toPassage();
  },
  rate(button) {
    S.rating = button.dataset.v;
    render({ keepScroll: true });
    $(".lagoon")?.classList.remove("arrive");
    if (S.rating === "yes") ACTS.roll();
  },
  roll() {
    const otter = $(".otter");
    if (!otter) return;
    otter.classList.remove("roll");
    void otter.offsetWidth;
    otter.classList.add("roll");
    if (river) ripple({ x: parseFloat(otter.style.left), y: parseFloat(otter.style.top) + 14 });
  },
};

const PROTO = {
  variant(step) {
    const keys = Object.keys(VARIANTS);
    S.variant = keys[(keys.indexOf(S.variant) + Number(step) + 3) % 3];
    go(["choose", "trouble"].includes(S.screen) ? S.screen : "choose");
  },
  screen(name) {
    if (name === "done" && nextOpen() >= 0) S.picks = ["read", "read", "passed"];
    if (["choose", "trouble"].includes(name) && nextOpen() < 0) {
      Object.assign(S, { picks: ["open", "open", "open"], fresh: true, otterAt: 0 });
    }
    if (name === "read") S.picks[S.cur] = "read";
    go(name);
  },
  phone() {
    S.phone = !S.phone;
    render();
  },
  dark() {
    S.dark = !S.dark;
    chrome();
  },
  reset() {
    Object.assign(S, {
      picks: ["open", "open", "open"],
      fresh: true,
      otterAt: 0,
      rating: null,
      queue: false,
      cur: 0,
    });
    S.saved.clear();
    go("choose");
  },
};

document.addEventListener("click", (event) => {
  const proto = event.target.closest("[data-proto]");
  if (proto) return PROTO[proto.dataset.proto](proto.dataset.v);
  const act = event.target.closest("[data-do]");
  if (act?.dataset.do) ACTS[act.dataset.do](act);
});

document.addEventListener("keydown", (event) => {
  if (event.metaKey || event.ctrlKey || event.altKey) return;
  if (event.key === "ArrowLeft") PROTO.variant(-1);
  if (event.key === "ArrowRight") PROTO.variant(1);
  if (event.key === "Escape" && S.screen === "read") ACTS.back();
});

let width = 0;
new ResizeObserver(() => {
  if (pane.clientWidth === width) return;
  width = pane.clientWidth;
  if (river && !river.moving) drawRiver();
}).observe(pane);

if (S.screen === "read") S.picks[S.cur] = "read";
if (S.screen === "done" && nextOpen() >= 0) S.picks = ["read", "read", "passed"];
S.deck = Math.max(0, nextOpen());
document.fonts.ready.then(() => render());
