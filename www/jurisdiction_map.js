// Landing page map and tribal list. The page is rendered by Shiny's
// renderUI, so all handlers are delegated from the document.
(function () {
  function pick(id) {
    Shiny.setInputValue("pick_jurisdiction", id, { priority: "event" });
  }

  function tip(el) {
    var wrap = el.closest(".jmap-wrap");
    return wrap ? wrap.querySelector(".jmap-tip") : null;
  }

  // Hover: raise the shape above its neighbours and the region outlines so
  // the enlarged version is not clipped, and show the tooltip.
  document.addEventListener("mouseover", function (e) {
    var el = e.target.closest && e.target.closest(".jmap .jur");
    if (!el) return;
    if (el.classList.contains("on") && el.parentNode.lastChild !== el) {
      el.parentNode.appendChild(el);
    }
    var t = tip(el);
    if (!t) return;
    var on = el.classList.contains("on");
    t.innerHTML =
      "<b></b><br><span class='tip-status'></span>";
    t.querySelector("b").textContent = el.getAttribute("data-name");
    t.querySelector(".tip-status").textContent =
      "EPA Region " + el.getAttribute("data-region") + " · " +
      (on ? "Available, click to open" : "Not yet available");
    t.style.display = "block";
  });

  document.addEventListener("mousemove", function (e) {
    var el = e.target.closest && e.target.closest(".jmap .jur");
    if (!el) return;
    var t = tip(el);
    if (!t) return;
    var box = el.closest(".jmap-wrap").getBoundingClientRect();
    var x = e.clientX - box.left + 14;
    var y = e.clientY - box.top + 14;
    if (x + t.offsetWidth > box.width) x = e.clientX - box.left - t.offsetWidth - 14;
    t.style.left = x + "px";
    t.style.top = y + "px";
  });

  document.addEventListener("mouseout", function (e) {
    var el = e.target.closest && e.target.closest(".jmap .jur");
    if (!el) return;
    var t = tip(el);
    if (t) t.style.display = "none";
  });

  document.addEventListener("click", function (e) {
    var el = e.target.closest && e.target.closest(".jmap .jur.on, .tribe-item.on");
    if (el) pick(el.getAttribute("data-id"));
  });

  document.addEventListener("keydown", function (e) {
    if (e.key !== "Enter" && e.key !== " ") return;
    var el = e.target.closest && e.target.closest(".jmap .jur.on");
    if (!el) return;
    e.preventDefault();
    pick(el.getAttribute("data-id"));
  });

  // Tribal list search
  document.addEventListener("input", function (e) {
    if (!e.target.matches || !e.target.matches(".tribe-search")) return;
    var q = e.target.value.trim().toLowerCase();
    var panel = e.target.closest(".tribe-panel");
    panel.querySelectorAll(".tribe-group").forEach(function (g) {
      var shown = 0;
      g.querySelectorAll(".tribe-item").forEach(function (b) {
        var hit = !q || b.getAttribute("data-name").toLowerCase().indexOf(q) >= 0;
        b.style.display = hit ? "" : "none";
        if (hit) shown++;
      });
      g.style.display = shown ? "" : "none";
    });
  });
})();
