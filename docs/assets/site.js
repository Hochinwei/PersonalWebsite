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

  // Site-wide 2px scroll-progress hairline along the pinned navbar bottom rule
  function setupNavScrollProgress() {
    var nav = document.querySelector("#quarto-header .navbar") || document.querySelector(".navbar");
    if (!nav) return;

    var track = document.createElement("div");
    track.className = "nav-scroll-track";
    track.setAttribute("aria-hidden", "true");
    var fill = document.createElement("div");
    fill.className = "nav-scroll-fill";
    track.appendChild(fill);
    nav.appendChild(track);

    var ticking = false;
    function syncNavMetricsAndScroll() {
      ticking = false;
      var header = document.getElementById("quarto-header") || nav;
      document.documentElement.style.setProperty("--navbar-h", header.offsetHeight + "px");

      var maxScroll = document.documentElement.scrollHeight - window.innerHeight;
      if (maxScroll <= 8) {
        track.classList.remove("is-visible");
        fill.style.transform = "scaleX(0)";
        return;
      }
      track.classList.add("is-visible");
      var y = window.scrollY || window.pageYOffset || 0;
      var ratio = Math.min(1, Math.max(0, y / maxScroll));
      fill.style.transform = "scaleX(" + ratio.toFixed(4) + ")";
    }

    function requestSync() {
      if (!ticking) {
        ticking = true;
        window.requestAnimationFrame(syncNavMetricsAndScroll);
      }
    }

    window.addEventListener("scroll", requestSync, { passive: true });
    window.addEventListener("resize", requestSync);
    if (document.fonts && document.fonts.ready) {
      document.fonts.ready.then(syncNavMetricsAndScroll);
    }
    syncNavMetricsAndScroll();
  }

  // About page interactions: sticky jump-bar scroll-spy, Band 2 disclosures, Band 4 tabs
  function setupAboutPage() {
    var shell = document.querySelector(".about-shell");
    if (!shell) return;

    var jumpLinks = Array.prototype.slice.call(shell.querySelectorAll(".about-jump-link[data-spy]"));
    var sectionIds = jumpLinks.map(function (a) { return a.getAttribute("data-spy"); });
    var reduceMotion = window.matchMedia && window.matchMedia("(prefers-reduced-motion: reduce)").matches;

    function setActiveJump(id) {
      jumpLinks.forEach(function (a) {
        a.classList.toggle("is-active", a.getAttribute("data-spy") === id);
      });
    }

    jumpLinks.forEach(function (link) {
      link.addEventListener("click", function (e) {
        var id = link.getAttribute("data-spy");
        var target = document.getElementById(id);
        if (!target) return;
        e.preventDefault();
        var navH = parseFloat(getComputedStyle(document.documentElement).getPropertyValue("--navbar-h")) || 60;
        var jumpBar = shell.querySelector(".about-jump-bar");
        var barH = jumpBar ? jumpBar.offsetHeight : 44;
        var top = target.getBoundingClientRect().top + (window.scrollY || window.pageYOffset) - navH - barH - 8;
        window.scrollTo({ top: Math.max(0, top), behavior: reduceMotion ? "auto" : "smooth" });
        setActiveJump(id);
        if (history.replaceState) history.replaceState(null, "", "#" + id);
      });
    });

    var spyTicking = false;
    function updateScrollSpy() {
      spyTicking = false;
      var navH = parseFloat(getComputedStyle(document.documentElement).getPropertyValue("--navbar-h")) || 60;
      var jumpBar = shell.querySelector(".about-jump-bar");
      var barH = jumpBar ? jumpBar.offsetHeight : 44;
      var refY = navH + barH + 56;
      var current = sectionIds[0];
      sectionIds.forEach(function (id) {
        var el = document.getElementById(id);
        if (el && el.getBoundingClientRect().top <= refY) current = id;
      });
      setActiveJump(current);
    }

    window.addEventListener("scroll", function () {
      if (!spyTicking) {
        spyTicking = true;
        window.requestAnimationFrame(updateScrollSpy);
      }
    }, { passive: true });
    updateScrollSpy();

    // Band 2: Optional click-to-expand disclosure rows
    shell.querySelectorAll(".about-interest-toggle").forEach(function (btn) {
      btn.addEventListener("click", function () {
        var targetId = btn.getAttribute("aria-controls");
        var extra = targetId ? document.getElementById(targetId) : null;
        if (!extra) return;
        var isOpen = btn.getAttribute("aria-expanded") === "true";
        btn.setAttribute("aria-expanded", String(!isOpen));
        extra.hidden = isOpen;
        var plus = btn.querySelector(".about-interest-plus");
        if (plus) plus.textContent = isOpen ? "+" : "\u2212";
      });
    });

    // Band 4: Zero-jump pill tabs with keyboard arrow navigation
    var tabs = Array.prototype.slice.call(shell.querySelectorAll(".about-pill-tab[role='tab']"));
    function activateTab(tab) {
      var panelId = tab.getAttribute("aria-controls");
      tabs.forEach(function (t) {
        var isTarget = t === tab;
        t.setAttribute("aria-selected", String(isTarget));
        var pId = t.getAttribute("aria-controls");
        var p = pId ? document.getElementById(pId) : null;
        if (p) p.classList.toggle("is-active", isTarget);
      });
      if (panelId) {
        var activePanel = document.getElementById(panelId);
        if (activePanel) activePanel.classList.add("is-active");
      }
    }

    tabs.forEach(function (tab, idx) {
      tab.addEventListener("click", function () { activateTab(tab); });
      tab.addEventListener("keydown", function (e) {
        if (e.key !== "ArrowRight" && e.key !== "ArrowLeft") return;
        e.preventDefault();
        var nextIdx = (idx + (e.key === "ArrowRight" ? 1 : -1) + tabs.length) % tabs.length;
        tabs[nextIdx].focus();
        activateTab(tabs[nextIdx]);
      });
    });
  }

  function start() {
    var page = pageKey();
    document.body.setAttribute("data-page", page);

    relocateCategories(page);
    setupDeskScroll();
    setupNavScrollProgress();
    setupAboutPage();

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
