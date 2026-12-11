(() => {
  "use strict";

  function addCopyButtons() {
    const japanese = document.documentElement.lang.toLowerCase().startsWith("ja");
    const labels = japanese
      ? { copy: "コピー", copied: "コピーしました", failed: "コピーできませんでした" }
      : { copy: "Copy", copied: "Copied", failed: "Copy failed" };

    document.querySelectorAll(".org-src-container > pre.src").forEach((block) => {
      const button = document.createElement("button");
      const status = document.createElement("span");
      button.type = "button";
      button.className = "org-copy-button";
      button.textContent = labels.copy;
      status.className = "org-copy-status";
      status.setAttribute("role", "status");
      block.parentElement.insertBefore(button, block);
      block.parentElement.insertBefore(status, block);

      button.addEventListener("click", async () => {
        try {
          if (!navigator.clipboard || !navigator.clipboard.writeText) {
            throw new Error("Clipboard unavailable");
          }
          await navigator.clipboard.writeText(block.textContent);
          button.textContent = labels.copied;
          status.textContent = labels.copied;
        } catch (_) {
          button.textContent = labels.failed;
          status.textContent = labels.failed;
        }
        window.setTimeout(() => { button.textContent = labels.copy; }, 2000);
      });
    });
  }

  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", addCopyButtons, { once: true });
  } else {
    addCopyButtons();
  }
})();
