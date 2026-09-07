# Explore overlapping feed groups

Status: proposal, awaiting Reader feedback. This is a throwaway prototype on `codex/prototype-feed-groups`, based on merged Rill commit `9704dead`. It does not change the application, database, or live Library.

Open `index.html` directly in a browser. It has no dependencies or network requests. All data is illustrative and resets on reload. The model's state transitions and script syntax were checked locally; browser rendering could not be inspected because the browser tool blocks local file URLs.

## Question

Can one Subscription belong to several overlapping groups while keeping Rill's source-first reading experience simple, and can managing those memberships be easier than moving one feed at a time?

The working assumption is that groups should serve both organization and reusable reading queues. Naming, filter behavior, empty groups, and export are proposals, not settled domain decisions.

## Proposed language

Use **Groups** in the app, with tag-like membership chips. A group is a Reader-owned named set of Subscriptions used to choose feeds for reading. A Subscription can have zero, one, or many memberships. This is one concept with two useful presentations: a reading destination in the sidebar and editable chips in management.

This fits `CONTEXT.md` and ADR 0007: the Reader owns the organization of a Subscription; the shared Feed does not acquire global labels. Do not introduce separate Tags and Groups with indistinguishable behavior.

A feed group includes a feed's entries regardless of each entry's topic. An AI group is not a promise that every included article is about AI. Article tagging would be a separate design question.

## What to try

1. Add Engineering to Latent.Space while it remains in AI. Combine the groups: five distinct entries appear, although the group badges show two and five unread entries. Overlapping counts must not be added together.
2. Switch between matching any selected group and matching all. Any forms a broad mix; all selects feeds with every chosen membership. In the sample, all narrows the queue to two Latent.Space entries.
3. Read one Latent.Space entry in AI, then open Engineering. Its read state is shared across groups. Bulk mark-read also acts once per matching Feed Entry.
4. Remove the last membership from a feed. It remains subscribed and becomes available under Ungrouped. The empty group remains available to manage rather than silently disappearing.
5. In Manage feeds, select several feeds and add or remove a group. Existing memberships are retained when adding another one. Unsubscribe is a separate action; restore recovers memberships and read state.

## How this would fit Rill

- Keep the sidebar's group queues and collapsible individual feeds from PR #75. Membership overlap changes which feeds are included, not the underlying Documents or per-Reader reading state.
- Replace the single Folder selector and Move feed action with membership chips and Add/remove groups. A searchable management list with bulk selection addresses the scale of the current Library.
- Convert each existing folder into an initial group membership. Ungrouped is derived from active Subscriptions without memberships. Existing read/saved/starred state stays attached to the same entries.
- Use explicit Reader-owned group identities and membership records. Queries must scope both groups and Subscriptions to the Reader and filter before pagination. An `EXISTS` membership filter or a distinct set of feed IDs avoids multiplying entries through a membership join.
- Deduplicate only the same Feed Entry reached through multiple memberships. ADR 0007 still requires distinct entries from different feeds to retain their own provenance and state, even if they share an article URL.
- Do not change Orientation implicitly. Group selection currently scopes a reading queue, while Orientation has its own maintained selection and evidence. A group-scoped Orientation would need an explicit product choice and scope in its revision/reuse identity.
- Likewise, a group is a navigation preference, not new authority for agent chat or permission to send more Documents to a provider.

## Decisions to make before implementation

- Is Groups the clearest name, or would Tags better communicate overlapping membership?
- Should v1 expose combinations in the sidebar, or keep one group at a time with combinations as a later feature? The prototype exposes any/all to make the trade-off tangible.
- Should empty groups persist? This proposal says yes because explicit groups are useful while organizing. Deleting a group removes memberships, not Subscriptions.
- How should export preserve overlap? Today's `R/opml.R` carries one folder and drops repeated feed URLs, so the current importer/exporter cannot round-trip multiple memberships. Choose an explicit compatibility and full-fidelity backup policy before changing stored organization; do not silently lose extra memberships.
- If combinations become useful enough to pin, should a saved reading view be introduced later? Keep saved queries separate from manually maintained group membership.

## Current evidence

The local pure-model walkthrough produced five entries for AI-or-Engineering, two for their intersection, and four Engineering unread entries after one shared entry was marked read. Removing the last AI membership left the AI group empty while the Subscription remained active. These checks establish model behavior, not acceptance of the proposed interaction design.

Relevant sources: `CONTEXT.md`; `docs/adr/0007-separate-shared-sources-from-reader-libraries.md`; `R/server.R` folder navigation and scope handling; `R/db.R` Subscription and queue operations; `R/opml.R` import/export deduplication; PR #75.
