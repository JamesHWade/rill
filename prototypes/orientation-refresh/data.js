// PROTOTYPE. Every story, source and passage here is invented.
const QUESTION = "How much should a tool decide for you?";
const CHECKED = "8:29 AM";
const UNREAD = 52;
const CHECKED_COUNT = 36;

const PICKS = [
  {
    source: "Harbor Almanac",
    hue: 205,
    when: "3h",
    minutes: 6,
    title: "The ferry that stopped taking reservations",
    passage:
      "We had built a very good machine for deciding who should wait. Nobody had asked whether anyone needed to.",
    why: "Challenges the case for booking everything ahead.",
    note: "A ferry crossing loses its booking system for three days and the wait drops by more than half. The author asks what the system had been for.",
    body: [
      "For eleven years, the crossing to Aldersey ran on a booking system its operators were proud of. You chose a sailing, you chose a lane, and a screen at the gate told you that you had chosen well.",
      "It also produced, every Friday, a line of cars belonging to people who had done everything right. A family arrived forty minutes early for a slot that had moved. A plumber with a confirmed place watched an empty lane sail without him, because the lane was confirmed for somebody else.",
      "Then, last spring, the system went down for three days. The crew went back to waving. First car in the yard, first car on the boat. The average wait fell from fifty minutes to nineteen.",
      "The harbor manager keeps the printout pinned above the kettle. “{{We had built a very good machine for deciding who should wait. Nobody had asked whether anyone needed to.}}”",
      "It would be easy to make this a story about computers being foolish and people being wise. The crew would not thank you for it. They liked the booking system. It meant that nobody shouted at them, because the screen had already decided.",
      "What the three days showed was narrower than that. On most sailings there was room for everyone who turned up. The reservations were solving a shortage that existed on six Fridays a year, and creating a smaller one on all the others.",
      "The system is back now, for those six Fridays. The rest of the time there is a man called Tobias, a yard with no lines painted on it, and a wait you can see the end of from your own windscreen.",
    ],
  },
  {
    source: "Small Systems",
    hue: 150,
    when: "1d",
    minutes: 11,
    title: "Autopilot is a conversation",
    passage:
      "The dangerous moment is not when the system is wrong. It is when the system has been right for so long that you stop looking.",
    why: "Offers a habit for checking automated choices.",
    note: "Two pilots describe saying out loud what they expect the autopilot to do next, so that a surprise is something they can hear.",
    body: [
      "Before every descent, Ines and Marek say a sentence each. Hers is about what the aircraft is going to do. His is about what it will look like if it doesn’t.",
      "Nothing on the checklist asks for this. They started it on a long winter rotation, after a flight in which nothing went wrong and neither of them could remember the last hour of it.",
      "“People ask whether we trust the autopilot,” Ines says. “That’s not quite the question. {{The dangerous moment is not when the system is wrong. It is when the system has been right for so long that you stop looking.}}”",
      "So they talk to it, or at least about it. A prediction costs four seconds. If the aircraft does what they said, the prediction disappears. If it does something else, there is a small gap in the air where the sentence was, and both of them are already looking up.",
      "I have started doing this with much less dramatic machines. Before I run the script that files my invoices, I say how many I think there are. Last month I said twelve. It filed nine.",
      "The three missing invoices were my mistake and not the script’s. That is rather the point. The habit doesn’t catch the machine out. It keeps you in the room.",
    ],
  },
  {
    source: "The Long Kitchen",
    hue: 42,
    when: "2d",
    minutes: 5,
    title: "What the recipe cards left out",
    passage:
      "She wrote “flour until it feels right” because the card was never meant to do the cooking.",
    why: "Makes the case for leaving decisions out.",
    note: "An essay about instructions that stop on purpose. It reads as the other side of the question: a tool that helps because it refuses to decide.",
    body: [
      "My grandmother’s recipe box has forty-one cards in it, and not one of them would survive an editor. Quantities are missing. Oven temperatures are given as “hot.” The card for plum dumplings ends in the middle of a sentence.",
      "For years I thought of them as unfinished. I bought a scale. I made the dumplings nine times and wrote down everything, so that there would finally be a version anyone could follow.",
      "My version is reliable, and it is a little bit dead. It works on the flour I had that week, in the kitchen I had that year. When I moved somewhere damp it stopped working, and it gave me no idea why.",
      "Hers still worked. {{She wrote “flour until it feels right” because the card was never meant to do the cooking.}} It was meant to get you to the one moment where you had to pay attention, and then to get out of the way.",
      "I’ve put my cards back in the box behind hers. On the dumpling card I crossed out the weight and left the rest. Under it I wrote what the dough should feel like, which turned out to be much harder, and took me most of an afternoon.",
    ],
  },
];

const TOPICS = [
  {
    name: "Cities and getting around",
    note: "Mostly small changes to streets, and who notices them.",
    sources: "Curb & Corner · Harbor Almanac",
    stories: [
      "The bus stop that moved forty feet",
      "Why the night tram runs empty on purpose",
      "A short history of the curb cut",
      "Counting bicycles by ear",
      "The roundabout nobody voted for",
      "What a bench tells you about a street",
      "Parking minimums, explained with soup",
      "The last hand-painted street signs",
    ],
  },
  {
    name: "R and small data tools",
    note: "Practical posts on joins, file formats and tests.",
    sources: "Rowwise · Small Systems",
    stories: [
      "Joins that tell you what they dropped",
      "A spreadsheet is a program with a view",
      "A million rows on a ten-year-old laptop",
      "Small multiples for small questions",
      "When the CSV lies about its encoding",
      "One function per file, five years later",
      "Tests that read like sentences",
    ],
  },
  {
    name: "Rivers, coasts and weather",
    note: "Field notes on measuring water, and on putting it back.",
    sources: "Tidewater Notes · Harbor Almanac",
    stories: [
      "The creek they dug back up",
      "How a gauge station knows the river",
      "Fog, measured",
      "What the beavers did to the survey map",
      "Naming storms that never arrived",
      "A tide table for people who hate tables",
    ],
  },
  {
    name: "Making things by hand",
    note: "Slow work in wood, cloth and paper.",
    sources: "Bench Work · The Long Kitchen",
    stories: [
      "Sharpening, slowly",
      "The drawer that took a winter",
      "Mending as a way of reading cloth",
      "Bookbinding for left-handers",
    ],
  },
  {
    name: "Music and sound",
    note: "Three pieces on how rooms change what you hear.",
    sources: "Low Volume",
    stories: [
      "The room is the instrument",
      "Field recording in a laundromat",
      "Tuning to the refrigerator",
    ],
  },
];

const LOOSE = [
  "Letters from a lighthouse, part nine",
  "Everyone has a favorite stapler",
  "A correction about the owl",
  "Notes on finishing a notebook",
  "The case for a smaller garden",
];
