// Adds a "#" permalink next to every heading in a post, shown on hover.
(function () {
  var headings = document.querySelectorAll(
    ".post-body h1[id], .post-body h2[id], .post-body h3[id], .post-body h4[id]"
  );
  headings.forEach(function (heading) {
    var link = document.createElement("a");
    link.className = "heading-anchor";
    link.href = "#" + heading.id;
    link.textContent = "#";
    link.setAttribute("aria-label", "Link to this section");
    heading.appendChild(link);
  });
})();
