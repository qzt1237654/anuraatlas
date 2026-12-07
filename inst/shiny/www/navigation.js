(function () {
  const sections = {
    overview: "Overview",
    database: "Call database",
    predict: "Species classifier",
    reference: "Field notes"
  };
  function displaySection(moveFocus) {
    const hash = window.location.hash.slice(1);
    if (hash === "maincontent") return;
    const page = Object.hasOwn(sections, hash) ? hash : "overview";
    document.querySelectorAll("[data-page]").forEach(function (section) {
      section.classList.toggle("is-visible", section.dataset.page === page);
    });
    document.querySelectorAll("[data-nav]").forEach(function (link) {
      if (link.dataset.nav === page) link.setAttribute("aria-current", "page");
      else link.removeAttribute("aria-current");
    });
    document.getElementById("currentPage").textContent = sections[page];
    document.title = sections[page] + " | Anura Atlas";
    if (moveFocus) {
      window.scrollTo(0, 0);
      document.getElementById("maincontent").focus({ preventScroll: true });
    }
    // Tell Shiny/DT that outputs on this page have become measurable.
    window.dispatchEvent(new Event("resize"));
    if (window.jQuery) {
      window.jQuery(document).trigger("shown");
      if (window.jQuery.fn.dataTable)
        window.jQuery.fn.dataTable.tables({ visible: true, api: true }).columns.adjust();
    }
  }
  document.addEventListener("DOMContentLoaded", function () { displaySection(false); });
  window.addEventListener("hashchange", function () { displaySection(true); });
})();
