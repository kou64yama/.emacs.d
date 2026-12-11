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

  function highlightCurrentSection() {
    const toc = document.getElementById("table-of-contents");
    if (!toc) return;

    const entries = Array.from(toc.querySelectorAll('a[href^="#"]')).flatMap((link) => {
      try {
        const target = document.getElementById(decodeURIComponent(link.hash.slice(1)));
        return target ? [{ link, target }] : [];
      } catch (_) {
        return [];
      }
    });
    if (!entries.length) return;

    let current = null;
    let scheduled = false;
    function update() {
      scheduled = false;
      let active = null;
      for (const entry of entries) {
        if (entry.target.getBoundingClientRect().top <= 100) active = entry;
      }
      const root = document.documentElement;
      if (window.scrollY > 0 && window.innerHeight + window.scrollY >= root.scrollHeight - 2) {
        active = entries[entries.length - 1];
      }
      if (active === current) return;
      if (current) current.link.removeAttribute("aria-current");
      if (active) active.link.setAttribute("aria-current", "location");
      current = active;
    }
    function scheduleUpdate() {
      if (!scheduled) {
        scheduled = true;
        window.requestAnimationFrame(update);
      }
    }
    window.addEventListener("scroll", scheduleUpdate, { passive: true });
    window.addEventListener("resize", scheduleUpdate);
    update();
  }

  function initialize() {
    addCopyButtons();
    highlightCurrentSection();
  }

  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", initialize, { once: true });
  } else {
    initialize();
  }
})();
