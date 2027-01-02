// The Ask Rill panel. The chat draws the messages, and this file adds what Rill
// puts in and around them: what it's doing, what to do with an answer, and the
// passage a question is about.
(function () {
  const app = () => document.getElementById("rill-app");
  const composer = () => document.querySelector("#reader_chat .shiny-chat-input [contenteditable]");
  const isOpen = () => Boolean(
    document.querySelector('.reader-agent-trigger[aria-expanded="true"]')
  );
  const copyOf = id => document.getElementById(id).content.cloneNode(true);

  function send(name, value) {
    window.Shiny?.setInputValue(name, value, { priority: "event" });
  }

  window.rillNewConversation = function (button) {
    send("new_conversation", Math.random());
    showConversations(false, false);
    // On a phone, the keyboard would cover the questions to start with.
    if (window.matchMedia("(hover: hover)").matches) window.rillOpenAskRill(button, true);
  };

  // Past conversations ------------------------------------------------------

  const conversations = () => document.getElementById("ask-rill-conversations");

  // The list takes the chat's place, and the stylesheet hides what's behind it.
  function showConversations(open, returnFocus = true) {
    const list = conversations();
    if (!list || list.hidden === !open) return;
    const button = document.querySelector(".reader-agent-history");
    list.hidden = !open;
    button.setAttribute("aria-expanded", String(open));
    send("conversations_open", open);
    if (open) {
      const search = list.querySelector("input[type=search]");
      search.value = "";
      search.hidden = true;
      list.focus({ preventScroll: true });
    } else if (returnFocus) {
      button.focus({ preventScroll: true });
    }
  }

  window.rillTogglePastConversations = () => showConversations(conversations().hidden);
  window.rillHidePastConversations = () => showConversations(false, false);

  function searchConversations() {
    const search = conversations().querySelector("input[type=search]");
    const rows = conversations().querySelectorAll(".conversation");
    // Once it's there, it stays until the list closes, or what it hid would be lost.
    if (rows.length > 6) search.hidden = false;
    const words = search.value.trim().toLowerCase();
    rows.forEach(row => {
      const title = row.querySelector(".conversation-title").textContent.toLowerCase();
      row.hidden = !title.includes(words);
    });
  }

  // A form in the row, until the Reader decides.
  function editConversation(row, form, button) {
    stopEditing();
    const edit = copyOf(form).firstElementChild;
    row.append(edit);
    edit.opener = button;
    const name = edit.querySelector("input");
    if (name) name.value = row.querySelector(".conversation-title").textContent;
    (name || edit.querySelector(".conversation-cancel")).focus();
    name?.select();
  }

  function stopEditing(returnFocus = false) {
    const edit = conversations().querySelector(".conversation-edit");
    edit?.remove();
    if (returnFocus) edit?.opener.focus();
  }

  document.addEventListener("submit", function (event) {
    const edit = event.target.closest(".conversation-edit");
    if (!edit) return;
    event.preventDefault();
    const id = edit.closest(".conversation").dataset.id;
    const name = edit.querySelector("input");
    if (!name) send("delete_conversation", id);
    else if (name.value.trim()) send("rename_conversation", { id, title: name.value });
    else return;
    stopEditing();
    conversations().focus({ preventScroll: true });
  });

  document.addEventListener("click", function (event) {
    const button = event.target.closest?.(".conversation button");
    if (!button) return;
    const row = button.closest(".conversation");
    if (button.matches(".conversation-open")) {
      send("open_conversation", row.dataset.id);
      showConversations(false);
    } else if (button.matches(".conversation-rename, .conversation-delete")) {
      editConversation(row, button.classList[button.classList.length - 1], button);
    } else if (button.matches(".conversation-cancel")) {
      stopEditing(true);
    }
  });

  // Escape leaves what was opened last: the form, and then the list.
  document.addEventListener("keydown", function (event) {
    if (
      event.key !== "Escape" || event.defaultPrevented || event.isComposing ||
      !conversations() || conversations().hidden ||
      !event.target.closest?.("#reader_agent_sidebar")
    ) return;
    event.preventDefault();
    if (conversations().querySelector(".conversation-edit")) stopEditing(true);
    else showConversations(false);
  });

  // In an answer ------------------------------------------------------------

  // The chat drops buttons from a message, so Rill sends an empty element and
  // this page fills it in. The chat can reuse one for the next message.

  // What Rill has done, and what it's doing now.
  customElements.define("rill-progress", class extends HTMLElement {
    static observedAttributes = ["data-done", "data-now"];
    connectedCallback() {
      if (!this.firstChild) {
        const now = document.createElement("p");
        now.append(copyOf("answer-stream"), document.createElement("span"));
        this.append(document.createElement("ul"), now);
      }
      this.draw();
    }
    attributeChangedCallback() { this.draw(); }
    draw() {
      if (!this.firstChild) return;
      const [steps, now] = this.children;
      const done = (this.dataset.done || "").split("\n").filter(Boolean);
      // Older steps leave from the top. The rest stay, so only a new one moves.
      const stays = () => Array.from(steps.children)
        .every((step, index) => step.textContent.trim() === done[index]);
      while (steps.firstChild && !stays()) steps.firstChild.remove();
      for (const text of done.slice(steps.children.length)) {
        const step = copyOf("answer-step");
        step.querySelector("span").textContent = text;
        steps.append(step);
      }
      const words = now.querySelector("span");
      if (words.textContent !== this.dataset.now) words.textContent = this.dataset.now;
    }
  });

  // What the Reader can do with an answer.
  customElements.define("rill-answer", class extends HTMLElement {
    connectedCallback() {
      if (!this.firstChild) this.append(copyOf("answer-actions"));
      this.countSources();
    }
    // An answer from the open story alone has nothing to list. evidence.js counts
    // again when the passages of an answer change.
    countSources() {
      const button = this.querySelector('[popovertarget="answer-sources"]');
      const sources = sourcesOf(this);
      button.hidden = sources.every(({ kind }) => kind === "story");
      button.querySelector("span").textContent =
        sources.length === 1 ? "1 source" : `${sources.length} sources`;
    }
  });

  // The stories and pages that an answer quotes, in the order it does.
  function sourcesOf(answer) {
    const sources = new Map();
    window.rillPassagesIn(answer.closest(".shiny-chat-message")).forEach(mark => {
      const { kind, documentId, url, title, host, number } = mark.dataset;
      const key = documentId || url;
      if (!sources.has(key)) sources.set(key, { kind, title, host, mark, numbers: [] });
      const { numbers } = sources.get(key);
      if (!numbers.includes(number)) numbers.push(number);
    });
    return Array.from(sources.values());
  }

  function listSources(list, answer) {
    list.replaceChildren(...sourcesOf(answer).map(({ kind, title, host, mark, numbers }) => {
      const row = copyOf("answer-source").firstElementChild;
      const [name, place, where] = row.children;
      name.textContent = title || host;
      place.textContent = kind === "web" ? host : kind === "library" ? "Your Library" : "This story";
      where.textContent = numbers.join(", ");
      where.setAttribute("aria-label", `Passages ${numbers.join(", ")}`);
      row.addEventListener("click", () => {
        list.hidePopover();
        window.rillShowPassageCard(mark);
      });
      return row;
    }));
  }

  // Why a question has no whole answer.
  customElements.define("rill-outcome", class extends HTMLElement {
    static observedAttributes = ["data-message", "data-retry"];
    connectedCallback() {
      if (!this.firstChild) {
        const retry = document.createElement("button");
        retry.type = "button";
        retry.className = "btn btn-sm";
        retry.addEventListener("click", () => send("retry_agent_run", Math.random()));
        this.append(document.createElement("p"), retry);
      }
      this.draw();
    }
    attributeChangedCallback() { this.draw(); }
    draw() {
      if (!this.firstChild) return;
      const [message, retry] = this.children;
      message.textContent = this.dataset.message || "";
      retry.textContent = this.dataset.retry || "";
      retry.hidden = !this.dataset.retry;
    }
  });

  async function copyAnswer(button, text) {
    const label = button.querySelector("span");
    const before = button.dataset.label ||= label.textContent;
    try {
      await navigator.clipboard.writeText(text);
      label.textContent = "Copied";
    } catch (_error) {
      label.textContent = "Your browser blocked copying";
    }
    window.clearTimeout(button.reset);
    button.reset = window.setTimeout(() => { label.textContent = before; }, 2000);
  }

  // A card that the chat can't clip, under the button that opened it or above it.
  const answerCards = "#answer-menu, #answer-sources";
  let opener = null;

  function placeCard(card) {
    const from = opener.getBoundingClientRect();
    const below = window.innerHeight - from.bottom - 12 >= card.offsetHeight;
    const top = below ? from.bottom + 4 : from.top - card.offsetHeight - 4;
    const room = window.innerWidth - card.offsetWidth - 8;
    card.style.top = `${Math.max(8, top)}px`;
    card.style.left = `${Math.max(8, Math.min(room, from.left))}px`;
  }

  document.addEventListener("click", function (event) {
    const button = event.target.closest?.("[popovertarget], [data-answer-action]");
    if (!button) return;
    if (button.hasAttribute("popovertarget")) {
      opener = button;
      return;
    }
    // Closing the menu gives focus back to its button, which a dialog needs.
    const menu = button.closest("[popover]");
    menu?.hidePopover();
    const answer = (menu ? opener : button).closest("rill-answer");
    const action = button.dataset.answerAction;
    if (action === "copy") copyAnswer(button, answer.dataset.text);
    else send(action, answer.dataset.runId);
  });

  // It has no size until it's open, so it shows once it's in place. Tab can go
  // into it at once.
  document.addEventListener("beforetoggle", function (event) {
    const card = event.target;
    if (event.newState !== "open" || !card.matches(answerCards)) return;
    card.style.opacity = "0";
    if (card.id === "answer-sources") listSources(card, opener.closest("rill-answer"));
  }, true);

  document.addEventListener("toggle", function (event) {
    if (event.newState !== "open" || !event.target.matches(answerCards)) return;
    placeCard(event.target);
    event.target.style.opacity = "";
  }, true);

  // The card follows its answer, and closes when that has scrolled away.
  document.addEventListener("scroll", function (event) {
    if (!event.target.matches?.(".shiny-chat-messages")) return;
    const card = Array.from(document.querySelectorAll(answerCards))
      .find(one => one.matches(":popover-open"));
    if (!card) return;
    const view = event.target.getBoundingClientRect();
    const from = opener.getBoundingClientRect();
    if (from.bottom < view.top || from.top > view.bottom) card.hidePopover();
    else placeCard(card);
  }, true);

  // The passage a question is about -------------------------------------------

  const chip = () => document.getElementById("ask-rill-quote");
  const quoted = () => chip() && !chip().hidden ? chip().querySelector("q").textContent : "";

  function showQuote(passage) {
    if (!chip()) return;
    chip().querySelector("q").textContent = passage || "";
    chip().hidden = !passage;
  }

  function askAboutQuote(question) {
    send("ask_passage", { quote: quoted(), question, nonce: Math.random() });
    showQuote(null);
  }

  function emptyComposer() {
    composer().focus();
    document.execCommand("selectAll");
    document.execCommand("delete");
  }

  // The chat would send the words without the passage.
  function sendWithQuote(event) {
    const busy = document.querySelector('#reader_chat .shiny-chat-btn-send[data-state="cancel"]');
    if (!quoted() || busy) return;
    event.preventDefault();
    event.stopImmediatePropagation();
    const question = composer().innerText.trim();
    if (!question) return;
    emptyComposer();
    askAboutQuote(question);
  }

  document.addEventListener("keydown", function (event) {
    if (
      event.key === "Enter" && !event.shiftKey && !event.isComposing &&
      event.target === composer()
    ) sendWithQuote(event);
  }, true);

  document.addEventListener("click", function (event) {
    const target = event.target.closest?.("button");
    if (!target) return;
    if (target.matches("#reader_chat .shiny-chat-btn-send")) {
      sendWithQuote(event);
    } else if (target.matches(".reuse-question")) {
      reuseQuestion(target.closest(".shiny-chat-user-message"));
    } else if (target.matches(".ask-rill-quick")) {
      askAboutQuote(target.dataset.question);
    } else if (target.closest(".ask-rill-quoted")) {
      showQuote(null);
      composer().focus();
    }
  }, true);

  // The chat draws the questions, and Rill adds a pencil to each.
  function addPencils() {
    document.querySelectorAll(
      "#reader_chat .shiny-chat-user-message:not(:has(> .reuse-question))"
    ).forEach(question => question.append(copyOf("reuse-question")));
  }

  // Puts an earlier question back in the box, to change and ask again. Rill knows
  // what the Reader wrote from the run of the reply, which comes next.
  function reuseQuestion(message) {
    const question = ".shiny-chat-user-message";
    const parts = Array.from(document.querySelectorAll(
      `#reader_chat :is(${question}, rill-progress, rill-answer, rill-outcome)`));
    const reply = parts[parts.indexOf(message) + 1];
    const body = message.querySelector(".shiny-chat-message-body");
    const quote = body.querySelector("blockquote")?.innerText.trim() || "";
    const words = body.innerText.trim().slice(quote.length).trim();
    send("reuse_question", {
      run_id: reply?.dataset.runId || "",
      question: quote ? `> ${quote.replace(/\s+/g, " ")}\n\n${words}` : words,
      nonce: Math.random()
    });
  }

  document.addEventListener("DOMContentLoaded", function () {
    const chat = document.getElementById("reader_chat");
    if (chat) new MutationObserver(addPencils).observe(chat, { childList: true, subtree: true });
    conversations()?.addEventListener("input", searchConversations);
    // Rill draws the list again after a change, without what was searched for.
    const list = document.getElementById("conversations");
    if (list) new MutationObserver(searchConversations).observe(list, { childList: true });
    window.Shiny?.addCustomMessageHandler("rill-answer-ready", function (ready) {
      app().toggleAttribute("data-answer-ready", ready && !isOpen());
    });
    window.Shiny?.addCustomMessageHandler("rill-quote", message => showQuote(message.passage));
  });
})();
