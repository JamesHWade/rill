# rill 0.0.0.9000

* Send Rill a link and it keeps the link at once, then gets the text by itself. If it can't, because the site wants you to sign in or the link is a PDF, the link stays in your Library and says why. You can open the original, try again, or save the page from your browser into the same story. Any device that has your capture token can send links to `/api/v1/links`.

* Paste the address of a page under **Save a link** in **Manage feeds** to read it in Rill. It joins your Library at once, and its text follows a few seconds later.

* The Save to Rill extension for Chrome can now save a link without opening it. Right-click the link and choose **Save link to Rill**. Reload the extension at `chrome://extensions` to get it.

* Save pages and links from an iPhone's share sheet with the new [Save to Rill shortcut](https://github.com/JamesHWade/rill/tree/main/integrations/iphone). It needs your capture token and an address the iPhone can reach, such as your Mac's Tailscale address.

* A malformed capture request, or odd metadata in a page you preview, can no longer make Rill open an address or a file.

* The Mac service now records when you open Rill and what you do in the Personal OS usage report. Story titles, links, searches and passages stay out of the report.

* Orientation's question is now a line or two above the picks instead of half a screen, and Rill keeps new ones to about twelve words. Each pick is more compact too, with its reading time and with **Read**, **From the passage** and **Not for me** in one row, so more of them fit on the screen.

* You can now read Orientation's picks one after another. The next pick continues right below the story you're reading, with its passage and Rill's note, so you don't have to go back to choose. After the last one, you can rate the picks or ask for more from there. **All picks** in the toolbar takes you back to where you were.

* A pick you leave halfway now opens where you stopped, with **Start from the top** if you'd rather begin again. Orientation marks it **Started** instead of **Read**. Rill remembers the place for as long as the browser tab is open.

* Orientation now picks from up to 150 unread stories instead of the 36 newest, and each check starts fresh instead of holding on to its last picks. Because that sends your provider more titles, Rill asks for your permission once more before the next update.

* Once you open or turn down a pick, Orientation keeps the others until you've finished them, ask for more, or leave them for 18 hours. New picks made in the meantime wait behind **Show the new picks**. Until you start, each check still replaces them, but never while you’re on the page.

* The Orientation page stays still while you read it. When Rill draws it again, the pick you’re looking at stays where it is, and a passage you opened stays open.

* Ask Rill no longer replaces sentences with “I couldn’t verify this statement”. It was rejecting correct sentences that had a “not” in them. You now see everything the model wrote, with a short note after a number or a quotation that isn’t in the story.

* Ask Rill can now look beyond the open story. It searches your Library, your highlights and notes, and the web, opens links, and reads long stories to the end. Try “What else have I read about this?” A passage from another story opens that story at the right place.

* Save an answer from Ask Rill as a note in Obsidian, or in any folder on your computer. Set `RILL_NOTES_DIR`, then choose **Save as note** below an answer. You can edit it first. The note keeps the exact passages, with links back to them. To get a note on a whole conversation, ask Rill to write one.

* The Ask Rill panel is tidier. Starting over, earlier conversations, your ratings and deleting questions now sit in one row at the top. You can start a new conversation while Rill is still answering. If an answer arrives while the panel is closed, the Ask Rill button gets a dot.

* Ask Rill shows each step while it works, such as the searches it ran and the stories it read. Every answer now has its own buttons to save, copy, rate or ask again, not only the newest. When an answer stops or fails, the reason and a way to try again appear right there.

* Select words in a story and choose **Ask about this** to pin them above the question box. Ask your own question, or choose **Explain it**, **Check it** or **Find more**. The pencil on an earlier question now works: it puts the question back in the box, with its passage, so you can change it and ask again.

* Ask Rill's **Past conversations** opens in place of the chat and says how many questions each one has and when you last asked. You can switch to another conversation while Rill is still answering. The pencil now sits beside each question, and on a phone you no longer have to hold the question to find it.

* Each passage behind an Ask Rill answer now has a number. Point at one to light up the claim and the words it rests on, or choose it to read the quotation while the story moves to that place. Close it and the story goes back. The same numbers stand in the story's margin. On a phone, **Show in story** leaves a button that returns you to the answer.

* Ask Rill answers now set apart what isn't from a source: Rill's own reading, its background knowledge, and anything without a passage. An answer that draws on other stories or web pages lists them under **Sources**.

* Ask Rill asks for your permission once more, because it can now send parts of other stories. To keep it off the web, set `RILL_AGENT_WEB=false`.

* Rill's Home Screen icon now turns dark when you choose the Dark icon look on an iPhone or iPad. Its creams are slightly deeper so iOS can tell the otter from the background. If you've already added Rill, remove it and add it again to get the new icon.

* Hacker News threads show who posted and who wrote each comment again. Since early November, new reading copies had called everyone “[deleted]”. Copies saved before this fix keep the old label.

* Moving to the next or previous story in a queue is now almost instant. Rill gets the text of the nearby stories ready while you read. A story still counts as read only once you open it.

* On a phone, swiping past the last story in a queue now opens a page that says you've reached the end. If you skipped any stories, it offers the next unread one. You can also start a swipe on the **Next story** card below an article.

* Choose **Add to Library** in a link preview to keep the page you're reading. Rill saves the text on screen as a captured copy that only you can see. Open it in Rill to highlight it, write notes, or ask about it.

* Delete a page you captured or added from a link preview. Open it, choose **Delete…** and check what goes with it, such as highlights and questions. A story from one of your feeds stays, with Rill's copy instead of yours.

* On a phone, drag a story left to peek at the next headline. Flick to open it, ease back to keep reading, or swipe right to return to where you came from.

* Save the page you're reading to your Library from Chrome with the new Save to Rill extension in `integrations/browser`. It reads the page in your own browser, so it works on articles you had to sign in for.

* **Open in Notes** returns to the cited paragraph. **Open in Rill** focuses the exact words in the original reading copy. If Rill can't find them, it offers a retry and leaves other occurrences alone.

* If your reader moves, list its old addresses in Rill Passages to reopen citations at the current address from **From Rill**. Your Markdown stays unchanged.

* Rill Passages checks open edits and saved notes before adding or confirming a citation. In browsers with Web Locks, it also prevents two tabs from adding the same passage at once. If a lookup fails, check the vault name and choose **Retry lookup**.

* Run `scripts/check-polling.R` to see whether Rill is still checking feeds. It exits with an error when checks have stopped or too many feeds failed, so another tool can alert you (#119).

* Rill’s reading otter now fills the browser tab with no background. On the Home Screen, in the Library and beside Rill’s notes, it sits on warm ivory.

* Rill runs on a newer version of Deputy, with the same tools and limits for its agents. An answer that a provider paused or broke off now counts as unfinished, and so does a newsletter draft that ran out of room (#121).

* Point at a link in a story, footnote, or newsletter issue to preview it in place, or click a link to read the page in a modal without leaving Rill. Command-click, Control-click, and middle-click still open it in a new tab.

* Unread holds the last 30 days, so stories you never got to no longer pile up. Older ones aren't marked as read. They stay in **All stories**, in their feed, and in search. A story you opened, starred, saved, or captured waits in Unread until you read it.

* Rill checks for updates in the background without flashing a bar across the top of the page.

* Scrollbars are slim and take the page's colors, with no gray track. They darken while you point at the pane.

* Follow one question from Highlights. See related stories in your Library and choose whether it can guide Orientation, the newsletter or both.

* Open a passage in Obsidian or a configured Notes browser tab. Write directly in the note and choose **Add citation** to link the paragraph to the words you read. Rill Passages finds the paragraph again after you rename the note.

* On a Mac, Rill can find a versioned Homebrew installation of Node.js after a restart, so local Defuddle can keep preparing full articles.

* Choose **Link to passage** on a highlight to cite the exact words and reading copy, even after the story changes or the highlight is removed.

* Highlight passages in any story and write notes on them. Select some text and choose **Highlight** or **Add a note**, or press H. Choose a highlight to edit its note, copy it, or remove it, and **Undo** takes back anything you delete. Your highlights stay with the copy you read, so when a story changes, Rill says which ones the new text no longer has and shows you the old one (#231).

* The new **Highlights** page in the Library lists every passage you marked, by story, with your notes. Choose one to open the story there. Search as you type, change or remove a highlight in place, and **Download** what's listed as a Markdown file (#231).

* Ask Rill and the newsletter use your highlights and notes. A question carries the ones in the open story, and the newsletter gets the week's to help it choose stories and details. It never repeats your notes, and Rill doesn't publish an issue that does. The pages that turn each one on say that they're sent, and Orientation doesn't use them (#231).

* Rill's marks in a story are now a blue-green underline that matches its notes, and so is the passage that Ask Rill shows you. Yellow is only for your own highlights. The **Notes** button hides both kinds (#231).

* With local Defuddle, the reader and the scheduled feed check each prepare up to four articles at once. You can load a finished article while a slower one is still downloading.

* Orientation has a new page. Each pick shows its whole passage on a marker, with Rill's note beside it, and a stream runs past them to your other unread topics. The page takes the full width and the unread list folds away until you choose **Browse all unread** or a view. There are new pages for when Rill is looking, when you've finished, when nothing stands out, and when an update fails (#118).

* Orientation can be turned on from the page itself, which says what goes to the model provider and what stays in Rill. **Not now** hides the offer on that device (#118).

* Orientation moves a little as you use it. The otter drifts down to your next pick, a pick you pass on goes skipping downstream, and a title you open travels to the top of its story. Nothing moves if your system asks for reduced motion (#118).

* Orientation keeps the picks you finish on the page. Read ones open again, **Undo** takes back **Not for me**, and the question at the top no longer changes as you go (#118).

* Orientation asks at the end of each pick whether you want **More like this** or **Less like this**, and lets you mark a note as **Not useful**. One tap saves it, **Undo** takes it back, and the next update uses your recent choices as a hint. The page says which provider will see them (#118).

* Orientation asks how it did, right below the picks: **Were these the right stories?** and **Did Rill's notes help?** One tap saves each answer, and you can cross out the stories that missed and say in your own words what you want. The next Orientation gets your answers and shows what you told it. This replaces the **Rate this Orientation** dialog. Your old ratings stay in **My saved ratings** (#243).

* Orientation marks up to three more passages in each story it picks, with a short note beside each one: a key claim, something to check, or a limit. Press N for the next note, or hide them all with the marker button. Notes that restate the story or pad it out are left off (#118).

* Orientation moves you between picks. Next, Previous, J and K go to the other picks instead of the unread queue, the stream in the toolbar shows where you are, and **Start from this passage** opens a story at the passage behind the pick (#118).

* Orientation reads the stories it picks in full instead of judging long ones by their opening, and sends back its own first draft if it leans on stock phrases. Updates get more room: 8 model requests, 240,000 tokens, and five minutes (#118).

* Orientation waits for three new stories after you finish your picks instead of checking again right away. **Look again** asks for more when you want it (#118).

* The newsletter writes to you once a week about the stories that came in, each time in the manner of a different writer you might like: Matt Levine, Tyler Cowen, Hank Green, Patrick Collison, John Green or Ben Thompson. Rill checks every quotation and link against the stories first, and a week without good stories gets no issue. It is off until you turn it on from its page (#118).

* The newsletter arrives on Sunday morning even if Rill isn't open, when Rill runs on your Mac. It writes after the first feed check past 5 am, stops after two issues you haven't opened, and catches up when you come back. An issue that fails is tried again up to two times that week, and not at all if you need to sign in first (#118).

* The newsletter asks at the end of each issue whether you want **More like this** or **Less like this**. A writer you liked comes back sooner, one you didn't sits out the next round, and your recent choices give the next issue a hint about stories. **Undo** takes a choice back, and the page says which provider will see it (#118).

* Archiving a feed replaces unsubscribing. New stories stop, but the ones you opened, starred, or saved now stay in your Library, and you can restore the feed at any time (#118).

* Manage feeds points out feeds you've stopped opening, feeds that have gone quiet, and feeds that no longer exist, and says why. **Archive** and **Keep** each take one tap and can be undone in place (#118).

* Manage feeds suggests sites that the stories you open keep linking to, and names those stories. Rill contacts a site only when you add it, and **Not for me** is remembered (#118).

* Search keeps what you type if you start right after returning to the list from a story on a phone. The first letters could close the search and act as shortcuts instead (#118).

* Wide tables scroll inside the article so short words stay whole on narrow screens (#165).

* Ask Rill labels drafts while they arrive and keeps a warning beside interrupted answers whose passages went unchecked (#122).

* Closing Ask Rill with the keyboard returns focus to its button even if you moved back to the story while the panel was open (#122).

* Copying an answer or asking a follow-up keeps Rill’s notes beside the statements they are about (#122).

* Ask Rill lets you start, search, rename and delete conversations on the same reading copy. You can keep an answer running in the background while you read another conversation (#124).

* Ask Rill keeps completed exchanges for reading after 30 days. Older attempts and execution details expire, so Retry and follow-up questions no longer use them (#124).

* Ask Rill lets you delete all questions and answers for one reading copy after confirmation. Saved ratings keep their own copies (#124).

* On an iPad, an iPhone, and in Safari, **All stories**, **This week**, and **This month** stay on one line in the Library. The icons beside **Today** and **This month** no longer say "Fri" and "Aug" all year.

* Ask Rill keeps the partial answer label when you copy or reopen a reply that hit the model’s length limit. Follow-up questions leave that unfinished exchange out (#122, #124).

* Ask Rill adds a short note after a sentence with a number or a direct quotation that isn’t in the source. This includes a number the source uses for something else, such as a ferry’s passenger count given as its crossing time (#122).

* Ask Rill can continue a conversation after the first answer on PostgreSQL. Retry now tells you if an earlier exchange is unavailable instead of silently leaving it out (#124).

* Ask Rill labels a paragraph or list item that cites no passage, and distinguishes passages used for an interpretation (#122).

* Ask Rill now explains when a provider stops an answer because of a content filter or the conversation size limit. You can retry without saving the partial reply (#121).

* Turning off Orientation, changing its destination or disabling the Reader account now prevents a pending result from replacing the previous picks, even after you close the browser (#126).

* Add a feed using an internationalized host name. Its Unicode and ASCII spellings now lead to the same Subscription (#176).

* Ask Rill checks each cited passage against the original copy and the text the model received. It flags missing or ambiguous passages when you reopen an answer (#122).

* Manage feeds lists feeds that need attention first. You can search by name, Group, or status, including “unsubscribed” to find a feed to restore (#99).

* Keyboard skip links now move focus into the visible pane, including with reduced motion, the Library drawer open, or Ask Rill covering the article (#102).

* Feed copies with an audio or video player now say what you can play. About this copy explains where the recording comes from and what Ask Rill can read (#161).

* Find out why an answer or an Orientation went wrong. Set `RILL_RUN_RECORDS_DAYS` on your own computer, and Rill keeps each step of a run there for that many days. It's off by default, and hosted apps refuse it.

* With local run records enabled, `bash ~/.rill/library/rill/local/rill citations` shows how many statements passed Rill’s citation checks, how many lacked a citation and what Rill noted about the others. It keeps the questions and story text out of the report.

* A site that keeps answering "try again now" no longer holds up a feed check. Rill asks once more after a short pause, records the failure, and goes on to your other feeds.

* `chatgpt_login()` lets Ask Rill and Orientation use your ChatGPT plan instead of an API key, on your own computer. Sign in once, then set `RILL_AGENT_MODEL=chatgpt`. `chatgpt_models()` lists the models your plan includes, and `chatgpt_logout()` ends the sign-in. This no longer needs an unreleased version of ellmer (#118).

* Orientation uses GPT-6.3 Astra when Rill is connected to a ChatGPT plan. `RILL_ORIENTATION_MODEL` chooses another model from the same provider, and the page now names the model that picked your stories (#118).

* Run Rill on your own Mac and read on your phone. `bash inst/local/rill install` starts Rill when you log in, checks feeds hourly, saves a backup each night, and shares the app with your own devices through Tailscale. The new `RILL_IDENTITY_MODE=tailscale` opens Rill only for your Tailscale account and for browsers on the Mac itself (#119).

* Ask Rill and Orientation use OpenAI's `gpt-6.1-terra` unless `RILL_AGENT_MODEL` names another model. Before, an update to ellmer could change the model. Rill now needs ellmer 0.5.1 or later, which knows this model's price and so can keep each run’s cost limit (#165).

* Ask Rill now uses shinychat 0.5.1, which removes scripts, frames, and page styles from plain text in the chat, and returns keyboard focus to the question box when you stop an answer (#120).

* The count beside passages that share a marker, such as "1 / 2", has enough contrast to read (#120).

* Saving a page from your browser again updates its title and summary in the queue, and search finds only the words it has now (#133).

* The toolbar above a story can mark it read again after you mark it unread, and M does the same when the story isn't in the queue (#136).

* Rill looks for a new feed in the background, so a slow site no longer holds up you or anyone else on the server. You can stop looking or close the dialog, Rill keeps the address you typed until its feed is added, and Enter adds the feed (#159).

* Notices fit a phone's screen and leave its tab bar uncovered (#159).

* A story without a title no longer repeats its opening words in the queue (#159).

* On a phone, the Library stays open when you choose **Browse unread stories** and then open the Library before the queue is ready (#51).

* Rill asks before it sends your first question to a model provider. It names the provider and endpoint, says what it sends, links to the provider's data policy, and keeps your question while you decide. It asks again if the endpoint or policy changes, and Settings can turn questions off. External providers now need `RILL_AGENT_POLICY_URL` for questions as well as for Orientation (#123).

* Search your Library from above the queue, or press /. It finds words in titles, authors, and whole articles, marks them in the results, and keeps to the view and feed you're in, with one click to look everywhere. Quotes find an exact phrase and a minus sign leaves a word out (#133).

* Each story has an address. The browser's Back button leaves a story instead of leaving Rill, a reload returns to the story you were reading, and you can bookmark one (#136).

* Text settings, in the toolbar above an article, change its text size, typeface, and line length. Each device keeps its own choices, and your place in the article holds when they change (#136).

* Press ? for the list of keyboard shortcuts, which now include M to mark a story read or unread and A to open or close Ask Rill (#136).

* Links between parts of an article, such as footnotes, scroll to their target (#136).

* Rill has a new reading layout. One toolbar above the article holds every story action, the Library lists Orientation and all of its views in one place, and Settings has its own menu. The queue groups stories by day, shows each story's source in color, and puts the title first (#134, #96).

* The refresh button beside **Feeds** now also clears the stories you've read from **Unread**. If you have one open beside the list, it stays until you refresh after leaving it.

* Ask Rill closes when you open another story. It stays open when you go back to the same one.

* Ask Rill opens beside the article instead of over it. When the window is too narrow for both, the Library and then the queue step aside, and they come back when you close Ask Rill. The article keeps your place throughout (#134, #95).

* Between phone and desktop widths, the Library opens over the queue and closes after you choose something, so the article keeps its room. Phones have a tab bar for Orientation, Stories, Saved, and Library (#134, #101).

* One button on the article and one on Ask Rill give that pane the whole window and then restore the layout you had (#98).

* Each pane is a named landmark with its own skip link, and keyboard focus follows when a pane opens, closes, or moves aside (#102).

* The end of each article offers the next story in the queue (#134).

* Rill's stylesheet and scripts can stay in the browser's cache between visits and are fetched again when they change, and "Opening your Library" appears only when loading takes more than a moment (#137).

* Articles show only markup that Rill knows is safe, so a feed can't add its own buttons or components to the page. Links in articles open in a new tab, images load as you reach them without telling the image's site which page you were on, and one-pixel tracking images are removed (#129).

* Articles that feeds publish as HTML appear as written. Indented paragraphs no longer turn into code blocks, asterisks stay in place, code samples keep their blank lines, and task lists show which items are done (#129).

* Add feed accepts a bare site name such as `example.com`, `feed://` addresses, and sites that don't mention their feed. It skips comment feeds, and asks which one you want when a site offers several (#132).

* Rill reads JSON Feed as well as RSS and Atom (#132).

* Podcast episodes and other stories with audio or video have a player in the article, and YouTube stories show the video with its description (#132).

* Stories without a link, such as many podcast episodes and short notes, are no longer left out. A story without a title is named after its opening words instead of "Untitled" (#132).

* Titles show `It's` rather than `It&#8217;s`, and summaries keep words apart, leave out style rules, and no longer show Markdown symbols for pages captured in your browser (#132).

* Atom feeds that publish articles as page elements keep their paragraphs, links, and images (#132).

* Relative links and images lead to the article's site instead of the feed's host (#132).

* Story dates understand more time zones, including `CEST` and `BST`. A date in the future no longer pins a story to the top; it sorts by when Rill found it (#132).

* An hourly schedule now checks every feed hourly. Feeds were usually still a few seconds short of an hour when the next run started, so most were checked every other hour (#130).

* Rill checks several feeds at once, with at most four requests to one site at a time, so refreshing a large Library no longer waits for one slow site after another. Stories that haven't changed are no longer rewritten (#130).

* A feed's stories are saved together with the marker that tells its site what Rill already has. A refresh that was interrupted between the two could make the site answer "nothing new" and hide those stories for good (#130).

* A feed that permanently moves keeps its stories, Groups, and reading state, and answers to both addresses. When it moves to an address you also follow, the two become one feed with the reading state of both (#130).

* Feeds and OPML files with small mistakes, such as a bare `&`, an HTML entity like `&nbsp;`, stray control characters, damaged text, or something before or after the document, are now read instead of rejected (#130).

* Rill keeps the newest 500 stories from a feed that lists more, and refuses feeds larger than 20 MB (#130).

* Importing an OPML file fetches the new feeds in the background straight away, and reading a large file is several times faster (#130).

* A feed whose site says it is gone for good (HTTP 410) is marked in Manage feeds and no longer checked automatically. Rill also deletes polling records older than 30 days (#130).

* Rill now connects to feeds and article pages only at public addresses it looked up and checked beforehand, so a host name can't be pointed at your private network between the check and the request. These connections don't use an HTTP proxy (#131).

* An extracted article no longer replaces a feed's copy that holds much more of the story, for example when the page answers with a cookie notice, a bot check, or only the opening (#130).

* Local extraction (`DEFUDDLE_BACKEND=local`) always uses the copy of Defuddle that ships with Rill. `DEFUDDLE_COMMAND` is gone, because a separately installed command fetches pages without Rill's address checks (#131).

* A large Library stays quick. The queue, its counts, Orientation, and the background check for new stories no longer slow down as stories pile up, and starring or saving a story no longer reloads the whole view (#145).

* **Mark all as read** changes only stories that had arrived when Rill last listed them, so a story that comes in while you read stays unread (#146).

* A story you captured stays in your Library after you unsubscribe from its feed, along with its star, saved, and read state (#146).

* When a publisher corrects a story, opening it again shows the corrected text. A reading copy you chose, captured, or used in a conversation stays as it was (#146).

* Star and Save set what you asked for, so pressing the same button in two tabs no longer undoes the change (#146).

* The demo opens stories beyond the newest 500 (#146).

* Ask Rill keeps a story's conversation. Opening a story shows your earlier questions about it, and a new question builds on them. Reopen last answer used to show an answer without its question, and Rill had forgotten both (#141).

* You can leave a story while Ask Rill answers. Rill finishes in the background, says when the answer is ready, and shows it when you return (#141).

* A question no longer stops an Orientation update or waits for it. Both run at the same time (#139).

* Ask Rill shows the passages behind an answer. A number in the answer opens the exact words from the story, which Rill has looked up in its copy, and **Show in story** takes you to them. An answer without a passage says so (#122).

* **Mark all as read** has Undo. It brings back exactly the stories it changed, except any you have read since, and stays until you dismiss it or act on another story. The menu also says how many stories each choice will mark (#135).

* Select part of a story to have Ask Rill explain it or to ask your own question about it. The panel also suggests a few questions to start with, and copies an answer with one button (#142).

* An interpretation in Reader Memory accepts a passage copied from the page. Links, bold text, and line breaks in the passage used to make Rill reject it (#122).

* Orientation updates less often and wastes less. Reading a story during an update no longer discards it, an update needs three new stories or a used-up set of picks, updates are at least 30 minutes apart, and nothing is sent to the model when you have no unread stories (#140).

* Orientation shows each passage as the story does, without Markdown, and no longer rejects a quotation over a line break or a curly quote (#122).

* Ask Rill says why an answer failed, such as a rejected API key, a rate limit, or a provider that didn't reply. An answer that was finished when a limit tripped is kept, and a second Retry works (#141).

* A model provider that stops responding holds Rill up for at most two minutes, down from fifteen. Set the `ellmer_timeout_s` and `ellmer_max_tries` options to change the limits (#143).

* Ask Rill reads long stories. A story of more than about 10,000 words used to reach the model as a description of the file, not its text. Rill now sends up to about 20,000 words, and tells you when a longer story is cut short (#138).

* Ask Rill and Orientation work with models that have no published price, such as those served by Ollama. Token, request, and time limits still apply to them (#138).

* Ask Rill's answers are asked to be short and to keep what the story says apart from Rill's own reading of it. They can no longer load images or other content from the web (#138).

* Orientation finishes again when you have many unread stories. Its list of stories was being split into pieces, and fetching them used up the update's requests before it could make picks (#115).

* Orientation updates get more room: 6 model requests, 160,000 tokens, and three minutes, so an update with many unread stories can still correct a rejected quote and finish (#116).

* Manage feeds starts with adding a feed, keeps Done and a close button in view while its body scrolls, makes Retry failed feeds a secondary action, gathers the Group tools under one heading, and asks before deleting a Group (#99).

* Ask Rill shows its greeting again after you open a story. Clearing the conversation for a new story used to remove the greeting until the page reloaded (#112).

* The rating buttons in Orientation and Ask Rill are smaller, and Browse unread stories now comes before Rate this Orientation (#112).

* Story cards take a feed's initials from its first two words, skipping "The" ("The R Blog" is RB, not TH), and feed details say when a feed was last checked in words such as "2 hours ago" (#112).

* On touch screens, a thin strip of the swipe action shows at the edge of each story, hinting that stories can be swiped (#100).

* The demo opens with six short stories that walk through reading, the keyboard, Ask Rill, Orientation, keeping your Library, and browser captures. They replace placeholder articles attributed to R Core, Posit, and CRAN (#111).

* Interface text is shorter and plainer. Ask Rill, Orientation, and the reading-copy details say what they do and what they send in everyday terms, Orientation settings name the environment variable to set when something is missing, and long Orientation quotes end at a word instead of mid-word (#111).

* Orientation rejects evidence quoted from Rill's own truncation notice while the agent can still correct it, instead of failing the update after the agent finishes (#110).

* A blank `RILL_ACTOR_ID` now uses the default Reader instead of opening a second, empty Library, and a question that can't be resumed after a reload reports its actual cause (#110).

* The reading queue is no longer capped at 150 stories. Long views show a count such as "150+", and **Show more stories** loads the next page (#110).

* Expanded Groups in the Library stay open when counts update, and keyboard focus returns to Star, Save, or Mark unread after you use them (#110).

* Opening, starring, saving, or marking stories now reports storage errors, including a story removed from your Library on another device, instead of closing the session (#110).

* The open article no longer rebuilds when you star or save it or when the Library refreshes in the background, so focus, text selection, and the reading-copy details stay put (#110).

* Manage feeds keeps a half-typed feed name and unsaved Group choices when the Library refreshes (#110).

* Keyboard shortcuts keep working after you choose a view, and no longer act on stories behind an open dialog (#110).

* Ask Rill no longer stops the app for every reader when an answer reaches its time limit or when a question waits for Orientation. Stop now interrupts an answer while it streams, and stopping a question that is waiting for Orientation re-enables the chat (#110).

* A fresh visit no longer reopens a story whose question you cancelled or that failed more than ten minutes ago; running answers and recent failures still reopen so Retry stays in view (#110).

* Reader Memory explains problems you can fix, such as a passage that appears more than once in the story, instead of reporting that the memory changed (#110).

* Reading copies now drop HTML comments, `noscript`, and other elements that browsers parse differently from Rill's sanitizer, so feed content can no longer run scripts in the reader (#109).

* Feed fetching never treats a response body or feed field as a URL or file path, checks each redirect before following it, rejects `*.localhost`, carrier-grade NAT, numeric, and IPv6 literal hosts, and no longer waits on `Retry-After` values over ten seconds (#109).

* Feeds keep their full `content:encoded` or Atom `content` when a shorter description comes first, ignore empty Media RSS `content`, read Atom author names without their URL or email, prefer publication dates over update dates, use permalink GUIDs for items without a link, and skip `atom:link` when finding a site's address (#109).

* RSS publication dates now keep their time zone offsets, such as `-0700`, so stories from feeds outside UTC sort correctly and appear in the right calendar view (#109).

* Feeds that declare their encoding only in the XML prolog, are encoded as UTF-16, or send Windows-1252 text without a charset now refresh instead of failing (#109).

* Opening a story whose feed item has no readable text now shows a placeholder copy instead of closing the session (#109).

* Mark older than a day as read now works with PostgreSQL storage; it previously ended the session (#109).

* Reader Memory now consumes Graft's public API4 artifact workflow while preserving exact reviewed decisions, retained evidence, and Reader-scoped consultation (JamesHWade/graft#91).

* Rill now requires R 4.3.0 or later, matching its Graft dependency (#104).

* Opt-in Reader Memory preserves explicitly accepted preferences and source-anchored interpretations privately through Graft, with correction, Archive, restore, and exact decision checks before Ask Rill consultation (#104).

* `evaluate_reader_feedback()` turns retained Reader ratings into offline vitals evaluations and compares independent helpfulness judgments against those ratings; `reader_feedback_samples()` preserves output identity, reasons, and historical provenance for analysis (#93).

* Orientation has a labeled button in the queue and article toolbar. Fresh visits no longer reopen the article from a completed answer; use Reopen last answer in the Library to return to that answer and its reading copy.

* Orientation now shows up to three independent picks in a compact row layout with the question as the headline, the first sentence of each exact Source Evidence passage inline, and the title as the read action; the agent evaluates up to 36 newest unread Documents within its source budget and folds the unpicked ones into up to five themes that open a scoped unread queue, with a computed totals line covering the whole unread queue (#51).

* Article navigation and read actions respond sooner. On phones, queue cards follow your finger as you swipe left to mark read; inside an article, swipe left for the next article or right for the queue. Successful action notices dismiss after eight seconds, with extra time while using Undo (#88).

* Browse a source-first article timeline with source excerpts and optional images, visible Save and Mark read actions, and swipe-to-read with Undo (#88).

* Reading and Ask Rill use scalable text and offer reversible pane focus controls (#82, #83).

* Document tool results show source details before inspectable original JSON (#84).

* Rating review renders retained Markdown, keeps optional reasons collapsed, and presents saved ratings as readable choices (#85, #86).

* Rate Orientation and Ask Rill outputs privately, with optional reasons and comments; review, revise, or withdraw saved ratings and their exact output snapshots (#74).

* Reading copies remain saveable when an extractor supplies a relative or nonstandard publication date, and local extraction diagnostics distinguish source HTTP failures from extractor failures (#78).

* Feed refresh tolerates unescaped `]]>` text in XML sources and rejects HTML directory pages mislabeled as XML (#78).

* Organize feeds into overlapping Groups, manage several feeds at once, and read feeds in any or all selected Groups. OPML preserves memberships and empty Groups when moving between Rill Libraries (#76).

* Folder buttons combine their feeds into one reading queue, with folder-scoped views and bulk read actions; individual feeds can be expanded beneath each folder (#75).

* Startup waits for the Library before announcing readiness and offers reload recovery after a delay; Ask Rill displays running and retry states, and dismissed dialogs restore keyboard focus (#50, #51).

* Scheduled polling uses Rill's bundled extractor and reports how many articles prepared or failed before reporting feed failures (#45).

* Mobile queues reveal Read and Save actions with a swipe or a named actions button, and reading supports previous/next swipes alongside visible buttons; page language, resize controls, and refreshing text have improved accessibility (#50).

* Feed refresh supports RSS 1.0 sources such as Nature and The Oatmeal, preserves saved entries when a feed is empty, and keeps the polling lock alive during slow fetches; scheduled polling prepares available articles before reporting source failures and includes failure counts by condition class in its logs (#45).

* Orientation lets its agent correct rejected source quotations before accepting a submission and correctly handles ellmer's typed card fields (#45, #50).

* Orientation reports failed evaluations with native error messages and expandable cause and backtrace details in the Reader session, offers an explicit retry, and preserves current selections while recovering; production traces distinguish reused attempts, failed requests, and published selections (#45, #50).

* Article preparation can use a bundled, versioned Defuddle CLI with Node.js or Deno, including Connect Cloud's Deno runtime, without installing JavaScript packages during reading (#45).

* Operational telemetry now separates article opening, database work, background queue and worker time, and extraction HTTP status and retries; Logfire traces correlate safe failure references without exporting article content, URLs, or raw exceptions (#45).

* Hosted startup no longer sends unnecessary database cancellation requests that can interrupt initialization; failed startup also closes its database pool (#45, #50).

* Articles open from saved or clearly labeled feed copies without waiting for extraction; full articles prepare in the background and after Feed refresh, with bounded retries and an explicit action to load a newer copy without changing an active reading or Ask Rill session (#45).

* Disabled Readers no longer keep Feeds eligible for scheduled polling; shared Feeds remain eligible while another active Reader follows them, and existing Subscriptions are preserved (#26).

* The hosted Library owner can review pending Access requests and approve an invited Reader into a separate, empty Library from the sidebar; approvals recheck the owner's identity and record who granted access (#26, #45).

* Today, This week, and This month now follow the browser's local calendar, show their date range and time zone, and keep Prepare on the same day; queue controls fit narrow sidebars and OPML import/export buttons share a consistent layout (#28, #47).

* Feed fallback copies preserve paragraphs, images, links, and lists, clearly identify themselves as feed copies, and offer a per-article retry; successful preparation upgrades selected fallbacks without deleting earlier copies or replacing browser captures (#28, #45).

* Today's Prepare action and `prepare_today()` now report safe failure details for each Feed Entry, distinguish extraction from storage failures, and provide references to content-free server logs while leaving missing copies retryable (#28, #45).

* Library refresh now runs in a separate background process with live progress, so you can keep reading, navigate, or close Manage feeds while new stories are fetched; refresh completion preserves your current reading and Subscription choices (#22, #28).

* Manage feeds now opens a searchable dialog with per-feed status, single-feed refresh, retry for failed feeds, existing-folder suggestions, and restoration of unsubscribed feeds; manual refresh records polling outcomes and reports only genuinely new stories (#28).

* `approve_reader_admission()` and `list_reader_admissions()` provide a privacy-safe operator workflow for admitting a verified identity to a new isolated Reader, while both hosted Auth0 adapters now record pending access requests and explain the next step to the invited person (#26, #45).

* Rill can now enforce an in-app Auth0 gate on public Shiny hosts such as Posit Connect Cloud, and the default branch can run due-Feed polling hourly under an explicit kill switch (#45).

* Hosted Rill now polls compact change fingerprints instead of repeatedly transferring Feed Entry and Document content, sharply reducing PostgreSQL network usage (#45).

* Hosted Rill now binds browser-capture credentials, captured Documents, standalone capture entries, and reading-copy selection to each Reader while retaining shared public Documents and immutable acquisition provenance, and admits additional Readers only after these isolation boundaries are installed (#21).

* Hosted Rill now stores active and inactive Subscriptions, folders, Feed labels, Entry state, and Reading History per Reader while keeping Feed acquisition shared and polling each Feed once while any Subscription is active; add, move, rename, unsubscribe, and OPML workflows all enforce the authenticated Library boundary (#20).

* Hosted Rill now resolves verified external identities through a durable Reader Identity module, records deduplicated pending admissions and mutable profile metadata, denies disabled Readers, and supports explicit, audited operator admission (#19).

* Hosted Rill now admits only configured Auth0 subjects to one private Reader, keeps Shiny behind oauth2-proxy, strips forged identity headers, and provides complete sign-out without retaining or forwarding provider tokens (#29).

* A non-root production image now runs Rill as either a loopback-only Shiny web process behind oauth2-proxy or a scheduled Feed poller, with local Compose and Render deployment guidance (#23).

* Orientation now maintains a source-grounded zero-to-three-Document reading path, preserves exact evidence and producer provenance, records explicit dismissals, durably preserves questions while yielding to User Engagement, and requires persistent per-Reader confirmation of its endpoint-bound Data Destination before automatic model use (#32).

* Ask Rill now embeds shinychat beside the selected story, streams a tightly bounded Deputy Agent over one immutable Document, and records each question in the durable Agent Run lifecycle with cancellation and Retry (#30).

* Rill now has a reading-otter identity across desktop and compact headers, browser and home-screen icons, and quiet reading states, paired river-mist daylight and warm ink-and-reed dark palettes, a system-aware appearance control, and an Atkinson Hyperlegible/Literata type system tuned for efficient navigation and comfortable reading.

* Navigation and the reading queue now use nested, fill-aware `bslib` sidebars that resize on wide screens, reduce to Queue plus reading canvas at medium widths, and become separate Library, Queue, and Reading surfaces on phones without discarding the selected Document (#47, #48).

* Orientation now distinguishes source Documents, agent interpretation, path rationale, and quoted evidence at every step; Reading exposes stored-copy provenance through `bslib`, and Ask Rill has a source-bound context panel with an explicit responsive trigger (#49).

* Rill now presents startup, loading, disconnected, reconnecting, progress, notification, validation, and recovery states as one accessible visual system, with a skip link, live status semantics, reduced-motion and forced-color support, and an inspectable responsive browser contract (#50).

* Feed navigation and the reading queue now remain independently scrollable when their contents exceed the viewport (#28).

* Feeds can now be given a reader-defined name under **Manage feeds**; the Reader's label is stored separately from source metadata and persists when the Feed is refreshed (#28).

* Defuddle extraction can now run through a locally installed CLI by setting `DEFUDDLE_BACKEND=local`; the hosted API remains the default.

* `DATABASE_URL` is now parsed into explicit PostgreSQL connection fields, including Neon SSL parameters, instead of being treated as a literal database name.

* Invalid feed publication dates no longer interrupt story rendering.

* Local browser captures can now be posted to the authenticated `/api/v1/captures` endpoint. Captured and Defuddle-produced content share an immutable, provenance-preserving document boundary for reading and future agent use.

* The reading queue now keeps opened stories in place until the view changes, uses contextual empty states, and has clearer keyboard focus and accessible labels.

* Reading-status controls can mark the current story unread, mark all stories in the current Feed scope as read, or mark stories older than 24 hours as read; bulk changes remain distinct from open history (#28).

* The reading queue can now sort stories by newest, oldest, recently added, Feed name, or story title (#28).

* The reading queue now includes Today, This Week, and This Month views based on local calendar boundaries and excludes future-dated stories (#28).

* The Today view and `prepare_today()` can now pre-build missing clean reading copies without overwriting successful documents; extraction failures and feed fallbacks remain retryable (#28).

* Trusted YouTube and Vimeo embeds now appear in clean reading copies through privacy-enhanced, sandboxed frames; arbitrary embedded frames remain blocked (#28).

* The reader now supports `J`/`K` navigation, `O` to open the original, `S` to save, and `F` to star.

* `poll_feeds()` backs off repeatedly failing Feeds from hourly retries to at most daily, while manual refresh remains immediate and successful checks restore the normal interval (#78).

* `poll_feeds()` refreshes only due shared Feeds, prevents overlapping runs, records durable per-Feed outcomes, tolerates isolated failures, and exits non-zero only for systemic errors or the configured failure threshold (#22).

* `read_opml()` and `write_opml()` import and export OPML 2.0 subscription lists, including nested feed folders; the Shiny app registers imports immediately under **Manage feeds** and leaves feed refresh as a separate action.
