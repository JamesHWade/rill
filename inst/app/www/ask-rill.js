// The Ask Rill panel: a new conversation, and a mark on the Ask Rill button when
// an answer arrives while the panel is closed.
(function () {
  const app = () => document.getElementById("rill-app");
  const isOpen = () => Boolean(
    document.querySelector('.reader-agent-trigger[aria-expanded="true"]')
  );

  window.rillNewConversation = function (button) {
    window.Shiny?.setInputValue("new_conversation", Math.random(), { priority: "event" });
    // On a phone, the keyboard would cover the questions to start with.
    if (window.matchMedia("(hover: hover)").matches) window.rillOpenAskRill(button, true);
  };

  document.addEventListener("DOMContentLoaded", function () {
    window.Shiny?.addCustomMessageHandler("rill-answer-ready", function (ready) {
      app().toggleAttribute("data-answer-ready", ready && !isOpen());
    });
  });
})();
