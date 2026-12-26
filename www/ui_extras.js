// Funkcje przeglądarki. Dane i wybór spotu należą do serwera Shiny.
(() => {
  "use strict";
  const byId = id => document.getElementById(id);
  const root = document.documentElement;
  const send = (id, value) => Shiny.setInputValue(id, value, {priority: "event"});
  let table, selected, region, lastOrder, connected = false;
  const period = () => byId(document.querySelector("#data_mode :checked").value === "forecast"
    ? "forecast_day" : "seasonal_month");

  function setTheme(theme) {
    const dark = theme === "dark";
    root.dataset.theme = dark ? "dark" : "light";
    root.dataset.bsTheme = root.dataset.theme;
    byId("sgThemeToggleBtn")?.setAttribute("aria-pressed", String(dark));
    if (connected) send("theme", root.dataset.theme);
    try { localStorage.setItem("swell_gear_theme", root.dataset.theme); } catch {}
  }
  let initial = new URLSearchParams(location.search).get("theme");
  try { initial ||= localStorage.getItem("swell_gear_theme"); } catch {}
  setTheme(initial);

  function syncPeriod() {
    const select = period();
    byId("prev_period").disabled = select.selectedIndex <= 0;
    byId("next_period").disabled = select.selectedIndex >= select.options.length - 1;
  }

  function preferences() {
    const values = {};
    document.querySelectorAll("#profile input[type=range]").forEach(el => {
      values[el.id] = el.valueAsNumber;
      const label = el.closest(".profile-range").querySelector("output");
      label.textContent = el.value + (el.id === "surfer_weight" ? " kg" : "");
    });
    if (connected) Shiny.setInputValue("preferences", values);
  }

  function highlight() {
    document.querySelectorAll("#ranking_table tbody tr").forEach(row => {
      const button = row.querySelector("[data-spot]");
      if (!button) return;
      const active = button.dataset.spot === selected;
      button.setAttribute("aria-pressed", String(active));
      row.classList.toggle("current", active);
    });
  }

  function showSelected(force = false) {
    if (!table || !selected) return;
    let index = table.column(9, {search:"applied"}).data().toArray().indexOf(selected);
    if (index < 0 && force && table.search()) {
      byId("search").value = "";
      table.search("").draw();
      index = table.column(9, {search:"applied"}).data().toArray().indexOf(selected);
    }
    const page = Math.floor(index / table.page.len());
    if (index >= 0 && page !== table.page()) table.page(page).draw("page");
    highlight();
  }

  function renderPager() {
    const info = table.page.info();
    byId("rank_range").textContent = info.recordsDisplay
      ? (info.start + 1) + "–" + info.end + " z " + info.recordsDisplay : "0 wyników";
    byId("prev_page").disabled = info.page <= 0;
    byId("next_page").disabled = info.page >= info.pages - 1;
    const container = byId("rank_pages");
    container.replaceChildren();
    for (let i = 0; i < info.pages; i++) {
      const btn = document.createElement("button");
      btn.type = "button";
      btn.textContent = i + 1;
      btn.setAttribute("aria-label", "Strona " + (i + 1));
      if (i === info.page) btn.setAttribute("aria-current", "page");
      btn.onclick = () => {
        table.page(i).draw("page");
        container.children[i]?.focus({preventScroll:true});
      };
      container.appendChild(btn);
    }
    highlight();
  }

  // DT przekazuje indeksy wierszy w kolejności bieżącego sortowania.
  window.sgRanking = instance => {
    table = instance;
    if (lastOrder) table.order(lastOrder);
    table.search(byId("search").value).draw();
    table.on("draw.dt", () => {
      lastOrder = table.order().map(pair => [pair[0], pair[1]]);
      renderPager();
    });
    const hints = ["Pozycja", "Spot i lokalizacja", "Wysokość i okres fali",
                   "Prędkość i kierunek wiatru", "Dopasowanie TOPSIS do Twojego profilu"];
    table.columns(":visible").every(function(i) { this.header().title = hints[i] + " · Sortuj"; });
    if (root.classList.contains("ranking-open")) toggleRanking(true);
    renderPager();
    showSelected();
  };

  function focusSpot() {
    const card = byId("spot_card");
    if (card.getBoundingClientRect().bottom < 100 || matchMedia("(max-width: 930px)").matches) {
      card.scrollIntoView({block:"start", behavior: matchMedia("(prefers-reduced-motion: reduce)").matches ? "instant" : "smooth"});
    }
  }

  function setExpanded(panel, expand) {
    // Po powiększeniu klawiatura pozostaje w aktywnym panelu.
    const dashboard = document.querySelector(".overview").parentElement;
    for (const el of [...dashboard.children, ...document.querySelectorAll(".topbar, .toolbar, footer")]) {
      if (!el.matches(panel)) el.inert = expand;
    }
  }
  function toggleRanking(expand) {
    const btn = byId("expand_ranking");
    const panel = btn.closest(".leaderboard");
    setExpanded(".leaderboard", expand);
    panel.classList.toggle("wide", expand);
    root.classList.toggle("ranking-open", expand);
    btn.title = expand ? "Zamknij powiększenie" : "Porównaj wszystkie parametry";
    btn.setAttribute("aria-label", btn.title);
    btn.setAttribute("aria-pressed", String(expand));
    table.columns([10, 11, 12, 13, 14]).visible(expand, false);
    if (!expand && table.order()[0]?.[0] >= 10) table.order([4, "desc"]);
    table.page.len(expand ? 20 : 5).draw();
    showSelected();
    if (!expand) btn.focus({preventScroll:true});
  }
  function toggleMap(expand) {
    setExpanded(".map-panel", expand);
    const btn = byId("expand_map");
    byId("map_panel").classList.toggle("wide", expand);
    root.classList.toggle("map-open", expand);
    btn.title = expand ? "Zamknij powiększenie" : "Powiększ mapę";
    btn.setAttribute("aria-label", btn.title);
    btn.setAttribute("aria-pressed", String(expand));
    window.dispatchEvent(new Event("resize"));
  }

  document.addEventListener("click", e => {
    const btn = e.target.closest("button");
    const dialog = e.target.closest("dialog");
    if (dialog && e.target === dialog) {
      const r = dialog.getBoundingClientRect();
      if (e.clientX < r.left || e.clientX > r.right || e.clientY < r.top || e.clientY > r.bottom) dialog.close();
    }
    if (btn?.dataset.open) {
      dialog?.close();
      const target = byId(btn.dataset.open);
      target.showModal();
      target.scrollTop = 0;
    }
    if (btn?.hasAttribute("data-close")) dialog?.close();
    if (btn?.hasAttribute("data-analysis")) {
      dialog?.close();
      document.querySelector("#main_tabs [value=tab_analysis]").click();
    }
    if (btn?.hasAttribute("data-season")) document.querySelector("#data_mode [value=seasonal]").click();

    const row = e.target.closest("#ranking_table tbody tr")?.querySelector("[data-spot]");
    if (row) {
      if (root.classList.contains("ranking-open")) toggleRanking(false);
      send("spot_pick", row.dataset.spot);
      focusSpot();
    }
    switch (btn?.id) {
      case "sgThemeToggleBtn": setTheme(root.dataset.theme === "dark" ? "light" : "dark"); break;
      case "prev_period": case "next_period": {
        const select = period();
        select.selectedIndex += btn.id === "prev_period" ? -1 : 1;
        select.dispatchEvent(new Event("change", {bubbles:true}));
        break;
      }
      case "prev_page": case "next_page": table?.page(btn.id === "prev_page" ? "previous" : "next").draw("page"); break;
      case "reset_profile":
        document.querySelectorAll("#profile input").forEach(el => {el.value = el.defaultValue;});
        document.querySelectorAll("#profile select").forEach(el => {
          el.value = el.querySelector("option[selected]").value;
          el.dispatchEvent(new Event("change", {bubbles:true}));
        });
        preferences();
        break;
      case "refresh_forecast": btn.disabled = true; break;
      case "back_best": send("best_pick", true); focusSpot(); break;
      case "expand_map": toggleMap(!root.classList.contains("map-open")); break;
      case "expand_ranking": if (table) toggleRanking(!root.classList.contains("ranking-open")); break;
    }
  });
  document.addEventListener("keydown", e => {
    if (e.key === "Escape" && root.classList.contains("map-open")) toggleMap(false);
    if (e.key === "Escape" && root.classList.contains("ranking-open")) toggleRanking(false);
  });
  document.addEventListener("input", e => {
    if (e.target.matches("#profile input")) preferences();
    if (e.target.id === "search") table?.search(e.target.value.trim()).draw();
    if (e.target.id === "sgDemoWindSlider") updateDemoWind(e.target.valueAsNumber);
  });
  document.addEventListener("change", e => {
    if (e.target.matches("#forecast_day, #seasonal_month, [name=data_mode]")) syncPeriod();
    if (e.target.id === "analysis_spot_id") send("analysis_pick", e.target.value);
    if (e.target.name === "main_tabs" || e.target.name === "data_mode") {
      requestAnimationFrame(() => window.dispatchEvent(new Event("resize")));
    }
  });

  $(document).on("shiny:connected", () => {
    connected = true;
    preferences();
    setTheme(root.dataset.theme);
    syncPeriod();
    updateDemoWind(byId("sgDemoWindSlider").valueAsNumber);
  });
  $(document).on("shiny:inputchanged", (e) => {
    if (e.name === "spot_map_marker_click" && e.value) {
      if (root.classList.contains("map-open")) toggleMap(false);
      if (matchMedia("(max-width: 930px)").matches) focusSpot();
    }
  });
  $(document).on("shiny:value", e => {
    if (e.name !== "forecast_14d_plot") return;
    // Plotly może ponownie tworzyć element przy każdej zmianie serii.
    const el = byId(e.name);
    $(el).one("plotly_afterplot", () => bindPlot(el));
  });
  function bindPlot(el) {
    if (!el?.on) return;
    el.removeListener("plotly_click", periodFromPoint);
    el.on("plotly_click", periodFromPoint);
  }
  function periodFromPoint(event) {
    const x = event.points[0]?.x;
    if (Number.isInteger(x)) send("chart_period", x);
  }
  Shiny.addCustomMessageHandler("sgReady", message => {
    root.classList.add("ready");
    root.classList.toggle("unavailable", !message.available);
    byId("refresh_forecast").disabled = false;
    requestAnimationFrame(syncPeriod);
  });
  Shiny.addCustomMessageHandler("sgSelection", msg => {
    const changed = msg.id !== selected || msg.region !== region;
    if (msg.region !== region) {
      byId("search").value = "";
      if (table) table.search("").draw();
    }
    selected = msg.id;
    region = msg.region;
    if (changed) showSelected(true);
  });

  function degToCompass(deg) {
    var dirs = ["N", "NE", "E", "SE", "S", "SW", "W", "NW"];
    return dirs[Math.round(((deg % 360) / 45)) % 8];
  }

  function angleDiff(a, b) {
    return Math.abs(((a - b + 540) % 360) - 180);
  }

  function updateDemoWind(deg) {
    var svg = document.getElementById("sgDemoWindSvg");
    var badge = document.getElementById("sgDemoWindBadge");
    var degEl = document.getElementById("sgDemoWindDeg");
    var descEl = document.getElementById("sgDemoWindDesc");
    if (!svg || !badge || !degEl || !descEl) return;

    var offshoreIdeal = 90;
    var delta = angleDiff(deg, offshoreIdeal);
    var label = "Onshore (od morza)";
    var color = "#E76F51";
    var desc = "Wiatr wieje z oceanu prosto na pla\u017c\u0119. Tworzy nieuporz\u0105dkowan\u0105 pian\u0119 (\u201echop\u201d) i psuje lico fali.";

    if (delta <= 45) {
      label = "Offshore (od l\u0105du)";
      color = "#16A34A";
      desc = "Wiatr wieje od lądu w stronę oceanu (różnica ≤ 45°). Może wygładzać powierzchnię fali.";
    } else if (delta <= 135) {
      label = "Cross-shore (boczny)";
      color = "#D97706";
      desc = "Wiatr wieje wzdłuż brzegu. Różnica przekracza 45° i nie przekracza 135°.";
    }

    degEl.textContent = deg + "\u00b0 (" + degToCompass(deg) + ")";
    badge.textContent = label;
    badge.dataset.type = delta <= 45 ? "land" : delta <= 135 ? "side" : "sea";
    descEl.innerHTML = "<strong>R\u00f3\u017cnica k\u0105towa \u0394 = " + Math.round(delta) + "\u00b0</strong> wzgl\u0119dem idealnego offshore (90\u00b0). " + desc;

    svg.innerHTML =
      "<circle cx='90' cy='90' r='76' fill='var(--bg-input)' stroke='var(--border-color)' stroke-width='1.5'/>" +
      "<path d='M 90 90 L 143 37 A 75 75 0 0 1 143 143 Z' fill='#16A34A' opacity='0.14'/>" +
      "<rect x='90' y='14' width='10' height='152' rx='4' fill='#E9C46A' opacity='0.55'/>" +
      "<text x='45' y='94' text-anchor='middle' font-size='9' font-weight='700' fill='#2A9D8F'>OCEAN (W)</text>" +
      "<text x='132' y='94' text-anchor='middle' font-size='9' font-weight='700' fill='#D97706'>L\u0104D (E)</text>" +
      "<g transform='rotate(" + deg + ", 90, 90)'>" +
      "<line x1='90' y1='20' x2='90' y2='82' stroke='" + color + "' stroke-width='4' stroke-linecap='round'/>" +
      "<polygon points='90,88 83,75 97,75' fill='" + color + "'/>" +
      "</g>" +
      "<circle cx='90' cy='90' r='4' fill='var(--text-main)'/>";
  }
})();
