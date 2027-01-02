# Rill

Rill is a personal, agent-native feed reader that keeps source material primary
while helping its reader decide what deserves attention and engage with it.

## Language

### Reader and reading

**Reader**:
An authenticated person with a private Library and reading history in Rill.
_Avoid_: User, actor, account

**Feed**:
A syndicated source of reading material that exists independently of any
Reader's decision to follow it.
_Avoid_: Subscription

**Feed Entry**:
A source-specific item published through a Feed. The same material published
through two Feeds remains two Feed Entries with distinct provenance.
_Avoid_: Story, Document

**Subscription**:
A durable Reader-owned membership that includes a Feed in their Library,
together with that Reader's organization and preferences. An archived
Subscription brings no new stories. It keeps those choices, and the stories the
Reader opened, starred, or saved, and can be restored.
_Avoid_: Feed, unsubscribe

**Group**:
A named Reader-owned collection of Subscriptions used to organize and filter
reading. A Subscription may belong to several Groups. Groups remain when empty;
Ungrouped means an active Subscription has no Group memberships. Reading state
belongs to the Reader and Feed Entry and is shared across every Group view.
_Avoid_: Folder, tag

**Library**:
A Reader's private collection of Subscriptions, Captures, reading-copy
selections, and reading state.
_Avoid_: Tenant, workspace, account

**Unread**:
The stories that still wait for a Reader: published in the last 30 days and not
read, or opened, starred, saved, or captured by the Reader and not read since.
An older story leaves Unread without being marked as read.
_Avoid_: Backlog, inbox

**Capture**:
A Reader-owned inclusion of an Original Source in their Library, backed by a
private immutable Document. It may refer to an accessible Feed Entry but never
creates a Subscription implicitly. Deleting it takes the Highlights and questions
made in it.
_Avoid_: Feed, Subscription, bookmark

**Sent Link**:
An address that a Reader sent to their Library and that Rill has no text for yet.
It's listed as a story and waits in Unread, but it has no Document, so there is
nothing in it to highlight, cite, or ask about. It becomes a Capture when Rill or
the Reader's browser brings the text.
_Avoid_: Capture, bookmark, read-later item

**Orientation**:
A maintained editorial selection that identifies unread stories deserving the
Reader's attention and gives an inspectable reason for each. It changes only
when available evidence or reading state materially changes. Opening or turning
down a pick starts it, and a started Orientation stays until the Reader finishes
it, asks for more, or leaves it for a day. Nothing replaces its picks while the
Reader is on its page. It's one stream: a page with all its picks, which goes on
under any pick the Reader opens.
_Avoid_: Ranking, recommendation feed, daily summary

**Newsletter**:
A weekly Issue that an agent writes for one Reader about what came into their
Library, in the manner of a named writer. An Issue links each fact to the Feed
Entry it came from. It is the agent's writing, never a Document or Source
Evidence, and a week without good material has none.
_Avoid_: Digest, summary, Feed Entry

**User Engagement**:
An explicit conversation, request, or acceptance from the reader. Opening,
saving, revisiting, or scrolling through a story does not count by itself.
_Avoid_: Passive engagement, behavioral signal

**Conversation**:
A durable, reader-visible history of User Engagement and agent responses. It is
not hidden working context, an execution trace, or accepted knowledge.
_Avoid_: Session Context, trace, Reader Memory

**Connection Cue**:
A brief, source-linked suggestion that the current story relates to earlier
reading. It may invite engagement but does not itself create a durable outcome.
_Avoid_: Conclusion, synthesis

**Reader Feedback**:
A Reader's explicit assessment of a particular agent output or execution,
retaining the rated output and its provenance for review. It remains private
and is neither Source Evidence nor Reader Memory. A rating of one pick, or of a
note on it, also gives the next Orientation a hint until it is withdrawn or 60
days old. So does what a Reader says about a whole Orientation: whether its
stories were right, whether Rill's notes helped, and their own words. A rating of an Issue does the same for the next Issue, and changes how
soon its writer returns.
_Avoid_: Implicit preference, approval

**Highlight**:
A passage of one Document that a Reader marked, kept in the Document's own words.
It belongs to the Reader, and nothing follows from making one. The marks an agent
makes on a story are not Highlights.
_Avoid_: Annotation, bookmark, Source Evidence, User Engagement

**Passage Link**:
A Reader's citation of one passage in one Document, including which occurrence
they meant. It survives changes to the Highlight. Opening it requires the
same Reader's access to the Document.
_Avoid_: Public link, Highlight ID

**Reading Question**:
One question the Reader chooses to follow across stories. Rill looks for its
words in the Library. The Reader can separately allow Orientation and the
newsletter to use it when choosing stories. It has no weight as evidence.
_Avoid_: Ask Rill exchange, inferred interest, Reader Memory

**Note**:
What a Reader wrote on one of their Highlights. It is the Reader's own thought,
not a claim from the source and not Reader Memory. A note that Rill wrote is
always called Rill's note.
_Avoid_: Comment, Reader Memory, Reading Artifact

**Saved answer**:
An answer the Reader kept as a Markdown file in their own folder, after reading
and perhaps editing it. It says that Rill wrote it. The file is theirs, and Rill
neither changes nor tracks it.
_Avoid_: Note, Reading Artifact, export

**Carry-forward**:
The transition from reading into a durable conclusion or follow-up after User
Engagement. It never occurs from passive behavior alone.
_Avoid_: Automatic follow-up, inferred conclusion

**Reading Artifact**:
A Reader-accepted Carry-forward outcome, such as a conclusion, briefing, open
question, or follow-up. It remains inspectable but does not become Reader
Memory or automatic Reader Context unless the Reader explicitly promotes it.
_Avoid_: Draft, Conversation, Reader Memory

**Reading Loop**:
Orientation followed by selection and reading, optional User Engagement for
understanding or connection-making, and an explicitly initiated Carry-forward.
_Avoid_: Agent workflow, chat session

### Agency and authority

**Action Proposal**:
A reader-visible preview of a bounded durable change an agent could make. It has
no effect until the Reader directly accepts it.
_Avoid_: Action, recommendation, tool call

**Approval**:
A Reader's direct request or acceptance authorizing one bounded outcome. It does
not authorize unrelated changes or future action outside standing maintenance.
_Avoid_: Blanket permission, tool permission

**Action Receipt**:
An inspectable Reading History record of an authorized action, its scope,
outcome, and reversal status. It is neither Reader Memory nor a Reading Artifact.
_Avoid_: Transcript, tool log, Reading Artifact

**Agent Run**:
One bounded execution attempt to produce a reader-visible agent outcome. It may
outlive a Reader's connection, never waits for Approval, and a retry creates a
new linked Agent Run.
_Avoid_: Conversation, Reading Loop, background task

**Run Record**:
Each step of one Agent Run, kept for a few days on the computer of a Reader who
asked for it, to find out why the run went wrong. Nothing in Rill depends on it.
_Avoid_: Conversation, Reading History, Action Receipt

### Evidence and interpretation

**Original Source**:
Material published outside Rill from which a Document is captured. It may
change independently of Rill.
_Avoid_: Document, Source Evidence

**Document**:
An immutable reading copy captured from an Original Source together with the
provenance and limitations of that capture.
_Avoid_: Original Source, live page

**Reading Copy Selection**:
A Reader's sticky choice of which accessible Document represents a Feed Entry
or Capture for reading. Without an explicit choice, the Reader follows the
current public reading copy.
_Avoid_: Document head, global selection

**Source Evidence**:
A specific passage in a Document, or in a web page an agent read for an answer,
used to inspect the support for an agent statement.
_Avoid_: Citation, Original Source, model knowledge

**Supported Claim**:
An agent statement that faithfully quotes or paraphrases Source Evidence
without material inference. Support does not mean independent truth.
_Avoid_: Fact, verified truth

**Interpretation**:
An explicitly identified agent statement that explains or synthesizes beyond
what Source Evidence directly states.
_Avoid_: Supported Claim, conclusion

**Background**:
An explicitly identified agent statement that comes from the model and not from
anything it read. Rill cannot check it.
_Avoid_: Source Evidence, Interpretation, outside knowledge

**Unsupported Gap**:
An explicit statement that the Source Evidence needed for an answer is missing
or insufficient.
_Avoid_: Guess, model knowledge

**Uncertainty**:
A plain-language qualification explaining limits such as incomplete coverage,
source disagreement, capture limitations, or inferential distance.
_Avoid_: Confidence score

**Reader Context**:
Reading History or Reader Memory used to explain why something was surfaced.
It does not support claims about a source or authorize Carry-forward.
_Avoid_: Source Evidence, passive authorization

### Knowledge and privacy

**Research Scope**:
The boundary of material an agent may consult for one outcome. It is limited to
the Library and its Documents unless User Engagement explicitly opens public
web research. A question to Ask Rill opens both, within what the Reader agreed
to send, unless the installation turns the web off.
_Avoid_: Corpus, ambient web access

**Data Destination**:
A named runtime or service that receives task-relevant Rill content. It
distinguishes processing within the Rill installation from delivery to an
external provider.
_Avoid_: Local, backend

### Memory

**Reading History**:
A record of observable reading activity and visible decisions about agent
actions. It may contribute Reader Context but is neither User Engagement nor
Reader Memory.
_Avoid_: Engagement, preference, Reader Memory

**Reader Memory**:
A Reader-confirmed preference, intention, or accepted outcome preserved across
sessions for future use. It is created only by direct request or acceptance.
_Avoid_: Reading History, profile, training data

**Session Context**:
Task-scoped instructions, evidence, and working synthesis available within the
current Reading Loop. A Conversation may persist, but hidden Session Context
does not become Reader Memory without direct request or acceptance.
_Avoid_: Conversation, Reader Memory, Reading History

**Memory Proposal**:
An occasional, non-blocking invitation for the Reader to create or revisit
Reader Memory. It is not memory until accepted.
_Avoid_: Inferred preference, automatic memory

**Archive**:
A Reader's choice to set something aside without losing it. Archived Reader
Memory or a Reading Artifact stays readable and restorable but is excluded from
automatic agent use. An archived Subscription stops bringing stories.
_Avoid_: Forget, hide

**Forget**:
A Reader's choice to permanently remove Reader Memory and its derived copies.
_Avoid_: Archive, hide

## Implemented Reader Memory boundary

The opt-in Reader Memory pilot retains explicitly accepted preferences and
source-anchored interpretations as Graft artifacts, selections, and decisions.
Rill owns Reader identity, Document access, the acceptance UI, and eligibility.
The agent has a read-only tool bound to one authenticated Reader and exact
accepted decisions; no tool argument can choose a Reader or grant approval.
Corrections preserve history, and Archive excludes a record from automatic use.
PostgreSQL persistence commits Graft objects and Rill's receipt together.
Permanent Forget and restored-backup admission remain a rollout gate.
