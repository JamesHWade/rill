// PROTOTYPE. This story, its author and its notes are invented.
window.STORY = {
  source: "The Long Kitchen", title: "What the recipe cards left out", author: "Nadia Ferrow",
  body: [
    "My grandmother’s recipe box has forty-one cards in it, and not one of them would survive an editor. Quantities are missing. Oven temperatures are given as “hot.” The card for plum dumplings ends in the middle of a sentence.",
    "For years I thought of them as unfinished. I bought a scale. I made the dumplings nine times and wrote down everything, so that there would finally be a version anyone could follow.",
    "My version is reliable, and it is a little bit dead. It works on the flour I had that week, in the kitchen I had that year. When I moved somewhere damp it stopped working, and it gave me no idea why.",
    "Hers still worked. She wrote “flour until it feels right” because the card was never meant to do the cooking. It was meant to get you to the one moment where you had to pay attention, and then to get out of the way.",
    "I’ve put my cards back in the box behind hers. On the dumpling card I crossed out the weight and left the rest. Under it I wrote what the dough should feel like, which turned out to be much harder, and took me most of an afternoon."
  ],
  rills: [
    { label: "Why Rill picked this", passage: "She wrote “flour until it feels right” because the card was never meant to do the cooking.", text: "It’s about instructions that stop on purpose, and what they leave to the cook." }
  ],
  mine: [
    { quote: "It works on the flour I had that week, in the kitchen I had that year.", note: "Same with my scripts. They work on the data I had that week." },
    { quote: "On the dumpling card I crossed out the weight and left the rest." }
  ]
};
window.LIST = [
  { title: "What the recipe cards left out", by: "The Long Kitchen · Nadia Ferrow", rows: [
    { quote: "It works on the flour I had that week, in the kitchen I had that year.", note: "Same with my scripts. They work on the data I had that week.", when: "Today" },
    { quote: "On the dumpling card I crossed out the weight and left the rest.", when: "Today" } ] },
  { title: "The ferry that stopped taking reservations", by: "Harbor Almanac · Owen Tarrant", rows: [
    { quote: "On most sailings there was room for everyone who turned up.", note: "Before adding a rule, count the days it would have helped.", when: "Thursday" } ] },
  { title: "Autopilot is a conversation", by: "Small Systems · Lena Voss", rows: [
    { quote: "A prediction costs four seconds.", when: "December 21" } ] }
];
window.storyHtml = () => STORY.body.map(p => `<p>${p}</p>`).join("");
window.listHtml = () => {
  const count = LIST.reduce((n, s) => n + s.rows.length, 0);
  const search = '<svg viewBox="0 0 16 16" aria-hidden="true"><path d="M11.742 10.344a6.5 6.5 0 1 0-1.397 1.398h-.001q.044.06.098.115l3.85 3.85a1 1 0 0 0 1.415-1.414l-3.85-3.85a1 1 0 0 0-.115-.1zM12 6.5a5.5 5.5 0 1 1-11 0 5.5 5.5 0 0 1 11 0"/></svg>';
  const down = '<svg viewBox="0 0 16 16" aria-hidden="true"><path d="M.5 9.9a.5.5 0 0 1 .5.5v2.5a1 1 0 0 0 1 1h12a1 1 0 0 0 1-1v-2.5a.5.5 0 0 1 1 0v2.5a2 2 0 0 1-2 2H2a2 2 0 0 1-2-2v-2.5a.5.5 0 0 1 .5-.5"/><path d="M7.646 11.854a.5.5 0 0 0 .708 0l3-3a.5.5 0 0 0-.708-.708L8.5 10.293V1.5a.5.5 0 0 0-1 0v8.793L5.354 8.146a.5.5 0 1 0-.708.708z"/></svg>';
  return `<div class="highlights"><header class="highlights-head"><h1>Highlights</h1><p>${count} passages from ${LIST.length} stories. Only you can see them.</p><div class="highlights-tools"><label>${search}<input type="search" placeholder="Search highlights and notes" aria-label="Search highlights and notes"></label><button type="button">${down}Download</button></div></header>${LIST.map(s => `<section class="hl-story"><h2><button type="button">${s.title}</button></h2><p>${s.by}</p>${s.rows.map(r => `<div class="hl-row"><button type="button" title="Open the story here"><span>${r.quote}</span></button>${r.note ? `<p class="hl-note">${r.note}</p>` : ""}<div class="hl-row-actions"><span>${r.when}</span><button type="button">${r.note ? "Edit note" : "Add a note"}</button><button type="button">Remove</button></div></div>`).join("")}</section>`).join("")}</div>`;
};
window.emptyHtml = () => `<div class="highlights"><div class="highlights-empty"><img src="rill-assets/rill-otter-reading.png" alt=""><h1>Nothing highlighted yet</h1><p>Select some text in a story, then choose <strong>Highlight</strong> or <strong>Add a note</strong>. The passages you keep are listed here, and only you can see them.</p></div></div>`;
