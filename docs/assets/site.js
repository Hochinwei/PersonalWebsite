/* Site chrome: page accent + blog filter/search toolbar + wordmark.
   Loaded on every page via _quarto.yml -> include-after-body. */
(function () {
  function pageKey() {
    var p = location.pathname.toLowerCase();
    if (p.indexOf("/projects") > -1) return "projects";
    if (p.indexOf("/blog") > -1) return "blog";
    if (p.indexOf("/about") > -1) return "about";
    if (p.indexOf("/cv") > -1) return "cv";
    if (p.indexOf("/contact") > -1) return "contact";
    return "index";
  }

  // Quarto renders a listing's category filter into the right margin sidebar.
  // On the blog index we relocate those chips into a unified horizontal toolbar
  // ("FILTER: [All] [AI] ..." on the left + live List.js search on the right)
  // directly above the post grid. Moving the nodes preserves quarto-listing.js
  // click handlers and URL hash filtering.
  function relocateCategories(page) {
    var sidebar = document.getElementById("quarto-margin-sidebar");
    var listing = document.querySelector("main.content .quarto-listing");
    if (!sidebar || !listing) return;

    var chips = sidebar.querySelector(".quarto-listing-category");
    if (!chips) return;

    var title = sidebar.querySelector(".quarto-listing-category-title");

    if (page === "blog") {
      var toolbar = document.createElement("div");
      toolbar.className = "blog-toolbar";

      var filterGroup = document.createElement("div");
      filterGroup.className = "blog-filter-group";

      var label = document.createElement("span");
      label.className = "blog-filter-label";
      label.textContent = "Filter:";
      filterGroup.appendChild(label);

      // Keep Quarto's hidden title node so triggering it clears active filters cleanly
      if (title) {
        title.style.display = "none";
        toolbar.appendChild(title);
      }

      // Prepend an explicit "All" pill with data-category="" (btoa("") === ""),
      // which quarto-listing.js natively highlights whenever the filter resets.
      if (!chips.querySelector('.category[data-category=""]')) {
        var allPill = document.createElement("div");
        var hasActive = !!chips.querySelector(".category.active");
        allPill.className = "category" + (hasActive ? "" : " active");
        allPill.setAttribute("data-category", "");
        allPill.textContent = "All";
        allPill.addEventListener("click", function () {
          if (title) {
            title.click();
          }
          chips.querySelectorAll(".category.active").forEach(function (el) {
            el.classList.remove("active");
          });
          allPill.classList.add("active");
        });
        chips.insertBefore(allPill, chips.firstChild);
      }

      // Keyboard accessibility for category pills
      chips.querySelectorAll(".category").forEach(function (pill) {
        pill.setAttribute("role", "button");
        pill.setAttribute("tabindex", "0");
        pill.addEventListener("keydown", function (e) {
          if (e.key === "Enter" || e.key === " ") {
            e.preventDefault();
            pill.click();
          }
        });
      });

      filterGroup.appendChild(chips);
      toolbar.appendChild(filterGroup);

      // Right-hand live search input wired to Quarto's List.js instance
      var searchWrap = document.createElement("label");
      searchWrap.className = "blog-search";
      searchWrap.setAttribute("aria-label", "Search essays and topics");
      searchWrap.innerHTML =
        '<svg class="blog-search-icon" width="14" height="14" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><circle cx="11" cy="11" r="8"></circle><line x1="21" y1="21" x2="16.65" y2="16.65"></line></svg>';

      var input = document.createElement("input");
      input.type = "search";
      input.className = "blog-search-input";
      input.placeholder = "Search essays, topics...";
      input.autocomplete = "off";
      input.addEventListener("input", function () {
        var q = input.value || "";
        var reg = window["quarto-listings"] || {};
        Object.keys(reg).forEach(function (id) {
          if (reg[id] && typeof reg[id].search === "function") {
            reg[id].search(q);
          }
        });
      });
      searchWrap.appendChild(input);
      toolbar.appendChild(searchWrap);

      listing.parentNode.insertBefore(toolbar, listing);
    } else {
      var rack = document.createElement("div");
      rack.className = "category-rack";
      if (title) rack.appendChild(title);
      rack.appendChild(chips);
      listing.parentNode.insertBefore(rack, listing);
    }

    if (!sidebar.children.length) sidebar.remove();
  }

  // Cap the "On my desk · Right now" ledger strictly to 3 visible rows;
  // any 4th+ row becomes smoothly scrollable inside the card.
  function setupDeskScroll() {
    var scroller = document.querySelector(".desk-scroll");
    if (!scroller) return;
    var rows = scroller.querySelectorAll(".desk-row");
    var countEl = document.querySelector(".desk-count");
    if (countEl) {
      countEl.textContent = rows.length > 3 ? ("3 of " + rows.length + " · scroll") : "";
    }

    function fitThreeRows() {
      if (rows.length <= 3) {
        scroller.style.maxHeight = "none";
        scroller.style.overflowY = "visible";
        return;
      }
      var h = 0;
      for (var i = 0; i < 3; i++) {
        h += rows[i].offsetHeight;
      }
      if (h > 0) {
        scroller.style.maxHeight = h + "px";
        scroller.style.overflowY = "auto";
      }
    }

    fitThreeRows();
    window.addEventListener("resize", fitThreeRows);
    if (document.fonts && document.fonts.ready) {
      document.fonts.ready.then(fitThreeRows);
    }
  }

  function start() {
    var page = pageKey();
    document.body.setAttribute("data-page", page);

    relocateCategories(page);
    setupDeskScroll();

    // Tag each nav item so it can hover in its own colour
    var map = { about: "about", blog: "blog", projects: "projects", cv: "cv", contact: "contact" };
    document.querySelectorAll(".navbar-nav .nav-link").forEach(function (a) {
      var label = (a.textContent || "").trim().toLowerCase();
      var key = map[label];
      if (!key) return;
      a.setAttribute("data-accent", key);
      if (key === page) a.classList.add("active"); else a.classList.remove("active");
    });

    // The wordmark: brand text becomes a hollow outline with a
    // gradient-filled twin stacked exactly on top of it.
    var brand = document.querySelector(".navbar-brand");
    if (brand && !brand.classList.contains("wordmark")) {
      var text = (brand.textContent || "Ho Chin Wei").trim() || "Ho Chin Wei";
      brand.classList.add("wordmark");
      brand.textContent = text;
      var fill = document.createElement("span");
      fill.className = "wordmark-fill";
      fill.setAttribute("aria-hidden", "true");
      fill.textContent = text;
      brand.appendChild(fill);
      brand.setAttribute("title", page === "index" ? "You are here \u2014 home" : "Back to home");
      if (page === "index") brand.classList.add("is-here");
    }
  }

  if (document.readyState === "loading") document.addEventListener("DOMContentLoaded", start);
  else start();
})();
