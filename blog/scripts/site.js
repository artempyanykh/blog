// Post niceties: a table of contents built from the section headings, and a
// "#" permalink next to every heading, shown on hover.
(function () {
  var body = document.querySelector(".post-body");
  if (!body) return;

  var headings = Array.prototype.slice.call(
    body.querySelectorAll("h1[id], h2[id], h3[id], h4[id]")
  );

  // Build the contents before the permalinks are added, so that heading text
  // is still clean.
  buildContents(
    headings.filter(function (h) {
      return h.tagName !== "H4";
    })
  );

  headings.forEach(function (heading) {
    var link = document.createElement("a");
    link.className = "heading-anchor";
    link.href = "#" + heading.id;
    link.textContent = "#";
    link.setAttribute("aria-label", "Link to this section");
    heading.appendChild(link);
  });

  function buildContents(sections) {
    // Short posts don't need one
    if (sections.length < 3) return;

    var level = function (h) {
      return Number(h.tagName.charAt(1));
    };
    var topLevel = Math.min.apply(null, sections.map(level));

    var nav = document.createElement("nav");
    nav.className = "toc";
    nav.setAttribute("aria-label", "Contents");

    var toggle = document.createElement("button");
    toggle.type = "button";
    toggle.className = "toc-toggle";
    toggle.textContent = "Contents";
    toggle.setAttribute("aria-expanded", "false");
    toggle.setAttribute("aria-controls", "toc-panel");

    var panel = document.createElement("div");
    panel.className = "toc-panel";
    panel.id = "toc-panel";
    panel.hidden = true;

    var list = document.createElement("ol");
    list.className = "toc-list";
    var links = sections.map(function (heading) {
      var item = document.createElement("li");
      item.className = "toc-l" + (level(heading) - topLevel);
      var link = document.createElement("a");
      link.href = "#" + heading.id;
      link.textContent = heading.textContent;
      item.appendChild(link);
      list.appendChild(item);
      return link;
    });

    panel.appendChild(list);
    nav.appendChild(toggle);
    nav.appendChild(panel);
    document.body.appendChild(nav);

    // On wide screens the contents sit in the margin and can stay open while
    // reading; elsewhere they overlay the text, so get out of the way quickly.
    var inMargin = window.matchMedia("(min-width: 1400px)");

    function setOpen(open) {
      panel.hidden = !open;
      toggle.setAttribute("aria-expanded", open ? "true" : "false");
      if (open) {
        markCurrent();
        var current = list.querySelector("[aria-current]");
        if (current) {
          panel.scrollTop = current.offsetTop - panel.clientHeight / 2;
        }
      }
    }

    toggle.addEventListener("click", function () {
      setOpen(panel.hidden);
    });

    list.addEventListener("click", function (event) {
      if (event.target.closest("a") && !inMargin.matches) setOpen(false);
    });

    document.addEventListener("click", function (event) {
      if (!panel.hidden && !inMargin.matches && !nav.contains(event.target)) {
        setOpen(false);
      }
    });

    document.addEventListener("keydown", function (event) {
      if (event.key === "Escape" && !panel.hidden) {
        setOpen(false);
        toggle.focus();
      }
    });

    // Highlight the section being read
    function markCurrent() {
      var current = -1;
      for (var i = 0; i < sections.length; i++) {
        if (sections[i].getBoundingClientRect().top <= 120) current = i;
        else break;
      }
      links.forEach(function (link, i) {
        if (i === current) link.setAttribute("aria-current", "true");
        else link.removeAttribute("aria-current");
      });
    }

    var scheduled = false;
    window.addEventListener(
      "scroll",
      function () {
        if (scheduled || panel.hidden) return;
        scheduled = true;
        window.requestAnimationFrame(function () {
          scheduled = false;
          markCurrent();
        });
      },
      { passive: true }
    );
  }
})();
