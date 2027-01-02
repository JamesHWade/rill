# Run Rill on your Mac and read on your phone

Rill runs on a Mac you own and keeps everything in PostgreSQL beside it.
[Tailscale](https://tailscale.com) connects your phone to it without opening it
to the internet. [ADR 0012](../adr/0012-run-the-personal-reader-on-the-readers-own-computer.md)
records why this is the default.

Use a Mac that stays awake, such as a desktop. In **System Settings › Energy**,
turn on **Prevent automatic sleeping when the display is off**. While the Mac
sleeps, your phone can't open Rill, feeds aren't checked, and the newsletter
waits.

## Set it up

1. Install R 4.3 or later, [Tailscale](https://tailscale.com/download), and
   PostgreSQL:

   ```sh
   brew install postgresql@18 node
   brew services start postgresql@18
   ```

2. Sign in to Tailscale on the Mac and on your phone with the same account.
3. From a clone of this repository, run:

   ```sh
   bash inst/local/rill install
   ```

4. Open the address it prints on your phone, then add it to your Home Screen.

The first time, Tailscale may ask you to turn on HTTPS for your network. The
first page can take several seconds or fail once, while Tailscale gets a
certificate and Rill downloads its fonts.

To change settings before anything starts, run `bash inst/local/rill configure`
first and edit `~/.rill/rill.env`.

## What it installs

The service keeps its settings in `~/.rill/rill.env`, Rill and its packages in
`~/.rill/library`, and logs and backups beside them. Rill comes from the `main` branch on
GitHub, so work in a clone never changes the copy you read with. Three launchd
agents start when you log in:

| Agent | What it does |
|---|---|
| `com.jameshwade.rill.web` | Runs the app on `127.0.0.1:7455` and restarts it if it stops. If you turned the newsletter on, writes it on Sundays. |
| `com.jameshwade.rill.poll` | Checks feeds hourly, and on waking if the Mac slept through a check. |
| `com.jameshwade.rill.backup` | Saves the database each night and keeps the newest 14 copies. |

## Personal OS usage report

The web service writes private monthly files such as `rill-2027-01.jsonl` in
`~/Library/Application Support/Personal OS/usage`. Set `RILL_USAGE_DIR=""` in
`~/.rill/rill.env` to turn this off, or set it to another dedicated folder.
Restart the service to apply the change. A separate `RILL_HOME` or a checkout
has no default folder. Rill works without Personal OS.

The report counts opens, story and feed actions, reading activity and failed
saves. A random visit code changes after five minutes away. When a highlighted
Orientation pick is visible on opening, the report can tell whether you opened
or skipped it. It gets no titles, links, text or story identifiers.

A background process checks Reading History every 30 seconds and retries
after a write failure. On first use it includes earlier actions in the month
they happened in Detroit. It leaves earlier app opens and visits unknown.
Reading time counts once per story and session, without a duration.

## Look after it

```sh
bash ~/.rill/library/rill/local/rill status
```

`status` checks the app, sharing, the last feed check, and the last backup. It
exits with an error if any of them needs attention. On a new install, that
includes the first feed check until it finishes and the first backup until
3:30 AM, unless you run `backup` yourself. The other commands are:

- `update` saves a backup, installs the latest Rill, and restarts it.
- `restart` applies changes to `rill.env`.
- `backup` saves a copy now.
- `chatgpt` signs in to ChatGPT, as described below.
- `uninstall` stops Rill and sharing. It keeps your database, settings, and
  backups, and deletes any run records.

Backups are on the same disk as the database. Include `~/.rill/backups` in Time
Machine or copy it elsewhere. To check one, restore it into a new database:

```sh
createdb rill_restored
pg_restore --no-owner --dbname=rill_restored ~/.rill/backups/<file>.dump
```

After you move to a new minor version of R, such as 4.6 to 4.7, delete
`~/.rill/library` and run `install` again from a clone.

## Use your ChatGPT plan

Ask Rill and Orientation can use a ChatGPT plan instead of an API key. On the
Mac, sign in:

```sh
bash ~/.rill/library/rill/local/rill chatgpt
```

Your browser asks you to let Rill use your plan. The command then lists the
models your plan includes. Set these in `~/.rill/rill.env` and run `restart`:

```sh
RILL_AGENT_MODEL=chatgpt
RILL_AGENT_POLICY_URL=https://help.openai.com/en/articles/5722486-how-your-data-is-used-to-improve-model-performance
```

`chatgpt logout` ends the sign-in. `chatgpt forget` also forgets the account, so
you can sign in to a different one. `uninstall` leaves you signed in, so run
`chatgpt logout` before it.

[Use a ChatGPT plan](../../vignettes/articles/agents.Rmd#use-a-chatgpt-plan)
covers the models, limits, and what OpenAI may do with what you send.

## Find out why an answer went wrong

Rill keeps your questions and answers, but not what the model did in between. To
keep that too, add this line to `~/.rill/rill.env` and run `restart`:

```sh
RILL_RUN_RECORDS_DAYS=14
```

From then on, each question, Orientation and newsletter leaves a file in
`~/.rill/run-records`. It holds your questions, and the instructions, story text,
highlights and notes the model got. It also holds what the model asked for and
what Rill refused. The files stay on this Mac, only your account can read them,
and they aren't in Rill's backups. Time Machine does copy them, unless you exclude
the folder.

Rill deletes each file after that many days. To stop, remove the line and run
`restart`. The next feed check deletes the files that are left.

### Check citations without printing a conversation

An answer can finish even if some statements have no support. With run records
on, this command lists your answers on the Mac, newest first.

```sh
bash ~/.rill/library/rill/local/rill citations
```

Each line starts with the record name. The first count shows how many requested
quotations Rill found. The second shows how many statements passed its checks.
A sentence with two citations counts once. Uncited statements count separately
from the ones Rill flagged. The report skips uncited interpretations labeled
**My reading**, sentences about your own highlights and notes, and explicit gaps
such as "The story does not say."

Each flag names the first check that failed. A marker can point to a missing
passage, or a number or a direct quotation can be absent from the source. Rill
keeps a flagged sentence in the answer and adds a note after it. The checks can't
tell whether a paraphrase is right.

**Recorded** counts were saved with the answer. For older records, **Replayed**
means the current checks ran on the saved text and reproduced the original
passage lookups. If the lookups differ, the report says the counts are
unavailable. It leaves incomplete answers unscored. Records from before
January 2027 can also show a negation check, which Rill no longer runs because it
rejected correct sentences. The command reads local records without changing them,
calling a model or connecting to the database.

### Inspect a run in detail

[scans](https://github.com/JamesHWade/scans) reads the files and points at what
went wrong. In a clone of Rill, install it with `pak::pak("JamesHWade/scans")`,
then list your records or look into one:

```sh
Rscript scripts/scan-run-records.R ~/.rill/run-records
Rscript scripts/scan-run-records.R ~/.rill/run-records <record>
```

The second command shortens each step. To read everything the model got, story
included, use R in the clone:

```r
pkgload::load_all()
read_run_record("~/.rill/run-records/<record>.rds")$turns
```

These commands call no model and send nothing anywhere. The output quotes your
stories, so read it before you paste it into an issue. To turn a problem into a
check that anyone can run, write a
[made-up case](../reading-evaluation.md#change-or-add-a-case) that fails the same
way.

## Move a hosted Library here

Move the Library; don't run it in both places. Starting either app interrupts
the other's unfinished questions.

1. Set the repository variable `RILL_POLLING_ENABLED` to `false` and stop the
   hosted app.
2. Run `bash inst/local/rill configure`. In `~/.rill/rill.env`, set
   `RILL_ACTOR_ID` to the hosted value. A different one opens an empty Library.
3. Copy the database. Use PostgreSQL tools at least as new as the hosted server,
   and its direct connection string rather than the pooled one:

   ```sh
   createdb rill_library
   pg_dump --format=custom --no-owner --no-privileges --file=hosted.dump "<hosted URL>"
   pg_restore --no-owner --exit-on-error --dbname=rill_library hosted.dump
   ```

4. Run `bash inst/local/rill install`, then compare your feeds, starred stories,
   and saved stories with the hosted app's.
5. Keep the hosted database until you trust the copy. It is your way back.

## Who can open it

- Rill admits browsers on the Mac itself and the Tailscale account in
  `RILL_TAILSCALE_LOGIN`. It refuses other accounts, people you share the Mac
  with, tagged devices, and Tailscale Funnel.
- The app listens only on the Mac's loopback address, so other devices on your
  Wi-Fi can't reach it. Other programs on the Mac can.
- Anyone holding your unlocked phone can read your Library. If you lose the
  phone, remove it from your Tailscale machines page.
- Browser captures and links sent to Rill use `RILL_CAPTURE_TOKEN` instead of
  your Tailscale account. Anyone who has it and can reach Rill can add pages to
  your Library, make Rill fetch a public page, and find out whether an address is
  in your Library, but can't read it. The
  [Chrome extension](../../integrations/browser/) and the
  [iPhone shortcut](../../integrations/iphone/) send it.

## Save answers as notes

Rill can save an answer from Ask Rill as a Markdown file, with the passages it
rests on. Choose a folder on this Mac, such as one in your Obsidian vault. Add it
to `~/.rill/rill.env` and run `restart`:

```sh
RILL_NOTES_DIR=~/notes/Rill
```

Rill creates the folder if the one above it exists. **Save as note** then appears
below each answer. You can edit the title and text before you save. Rill only adds
new files there and never changes one.

Each passage links back to its place in Rill. The links use `RILL_LINK_BASE_URL`,
as [citations](#cite-a-passage) do.

## Cite a passage

Open a yellow highlight and choose **Link to passage**. The link opens the
exact reading copy, including the right occurrence when a sentence appears
twice. It still works if you merge or remove the highlight. Creating the link
keeps a separate copy of the quoted words and pins the source in your Library.
Someone else cannot use the link to get into your Library.

Rill uses the address where you opened the reader, without query parameters.
If you use multiple addresses, set `RILL_LINK_BASE_URL` to the full HTTPS
address of the same Rill installation, including its path, and restart Rill.
Check that a signed-out visit requires authentication and a signed-in visit
opens the original passage. The setting changes new citations only.
If the address changes, keep the old route for existing Markdown links.
In each Rill Passages profile, [list the previous addresses](../../integrations/obsidian/README.md#when-the-reader-moves)
so the sidebar can open those passages at the new address.

If you already run a private browser vault with Ignis, you can add **Open
in Notes** to the passage dialog. Set `RILL_NOTES_BASE_URL` to its HTTPS
address, such as `https://notes.example.org/`. Leave off the query and
fragment. Set `RILL_NOTES_VAULT` to select a vault by name, or omit it to
let Ignis choose. Restart Rill. Install [Rill Passages](../../integrations/obsidian/)
in the browser vault and set its reader address to match `RILL_LINK_BASE_URL`.
Use the configured reader address when you open Rill. Only configure a
Notes site you trust with excerpts. Keep both sites behind sign-in.
