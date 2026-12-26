// Leaflet steruje pozycją mapy, Shiny jest źródłem rankingu i aktualnego wyboru.
(function () {
  "use strict";

  const labels = [
    [45, -19, "Atlantyk", "sea"], [39.8, -3, "Hiszpania"], [51.3, 18.8, "Polska"],
    [47.6, 2.8, "Francja"], [51, 10, "Niemcy"], [31, -6.3, "Maroko"],
    [53.5, -2.2, "Wielka Brytania"], [42.6, 13.2, "Włochy"], [56.8, 18, "Bałtyk", "sea"],
    [58.8, 14.7, "Szwecja"], [30, 2, "Algieria"], [36, 15, "Morze Śródziemne", "sea"],
    [49, 31.7, "Ukraina"], [54, -8, "Irlandia"], [39.4, -8, "Portugalia"],
    [55.06, 17.6, "Morze Bałtyckie", "sea"], [54.36, 18.65, "Gdańsk", "town"],
    [54.46, 17.03, "Słupsk", "town"], [54.69, 18.41, "Puck", "town"],
    [38.72, -9.14, "Lizbona", "town"], [41.16, -8.63, "Porto", "town"],
    [44.84, -0.58, "Bordeaux", "town"], [28.47, -16.25, "Santa Cruz", "town"]
  ];

  const coord = row => [row.lat, row.lon];
  const shortName = row => row.name.split(" (")[0];
  const score = row => Number.isFinite(row.topsis_score) ? Math.round(row.topsis_score) + "%" : "×";
  const tone = row => !Number.isFinite(row.topsis_score) ? "closed"
    : row.topsis_score >= 75 ? "high" : row.topsis_score >= 55 ? "mid" : "low";

  function node(tag, cls, text) {
    const el = document.createElement(tag);
    el.className = cls;
    if (text != null) el.textContent = text;
    return el;
  }

  function control(map, position, el) {
    const item = L.control({ position });
    item.onAdd = () => el;
    L.DomEvent.disableClickPropagation(el);
    L.DomEvent.disableScrollPropagation(el);
    item.addTo(map);
  }

  // Podkład wektorowy pozostaje lokalny. Kafelki są pobierane wyłącznie na życzenie.
  function setupBase(map, names) {
    const land = L.geoJSON(null, {
      interactive: false, className: "sg-land", smoothFactor: 0.6,
      attribution: '<a href="https://www.naturalearthdata.com/">Natural Earth</a>'
    });
    const vector = L.layerGroup([land, names]).addTo(map);
    const streets = L.tileLayer("https://tile.openstreetmap.org/{z}/{x}/{y}.png", {
      noWrap: true, attribution: '© <a href="https://www.openstreetmap.org/copyright">OpenStreetMap</a>'
    });
    const layers = L.control.layers({ "Wybrzeża": vector, "Ulice (online)": streets }).addTo(map);
    const trigger = layers.getContainer().querySelector(".leaflet-control-layers-toggle");
    trigger.title = "Warstwy mapy";
    trigger.setAttribute("aria-label", trigger.title);
    const warning = node("div", "sg-map-warning");
    warning.setAttribute("role", "status");
    control(map, "bottomleft", warning);

    let loaded = false;
    fetch("land.geojson").then(r => r.json()).then(data => {
      land.addData(data);
      loaded = true;
    }).catch(() => { warning.textContent = "Nie udało się wczytać mapy wybrzeży."; });
    streets.on("tileerror", () => {
      if (!map.hasLayer(streets)) return;
      map.removeLayer(streets);
      map.addLayer(vector);
      warning.textContent = loaded ? "Ulice niedostępne. Pokazujemy wybrzeża." : "Ulice niedostępne.";
      setTimeout(() => { warning.textContent = ""; }, 4500);
    });
  }

  function drawDirections(panel, row) {
    panel.replaceChildren(node("strong", "", shortName(row)));
    for (const [label, angle] of [
      ["Fala z", row.wave_dir], ["Wiatr z", row.wind_dir], ["Plaża w stronę", row.beach_azimuth]
    ]) {
      const line = node("div", "sg-bearing", label);
      if (Number.isFinite(angle)) {
        const arrow = node("b", "", "↑");
        arrow.style.transform = "rotate(" + angle + "deg)";
        arrow.setAttribute("aria-hidden", "true");
        const dir = ["N", "NE", "E", "SE", "S", "SW", "W", "NW"][Math.round(angle / 45) % 8];
        line.append(arrow, node("span", "", dir + " · " + Math.round(angle) % 360 + "°"));
      } else {
        line.append(node("span", "", "Brak danych"));
      }
      panel.append(line);
    }
  }

  function selectSpot(map, row) {
    const state = map.swell;
    map.closePopup();
    if (row.spot_id !== state.selected) state.focusNext = row.spot_id;
    Shiny.setInputValue(map.getContainer().id + "_marker_click",
      { id: row.spot_id, lat: row.lat, lng: row.lon }, { priority: "event" });
  }

  // W grupie można od razu wybrać każdego sąsiada, także na małym ekranie.
  function pickNearby(map, rows, selected) {
    const list = node("div", "sg-spot-picker");
    const zoom = node("button", "sg-pick-zoom", "Powiększ");
    zoom.type = "button";
    zoom.onclick = () => {
      map.closePopup();
      map.fitBounds(rows.map(coord), { padding: [55, 55], maxZoom: 12, animate: false });
    };
    const header = node("div", "sg-picker-header");
    header.append(node("strong", "", "Wybierz spot"), zoom);
    list.append(header);
    for (const row of rows) {
      const button = node("button", "sg-pick " + tone(row));
      button.type = "button";
      button.setAttribute("aria-pressed", row.spot_id === selected);
      const details = node("span", "", shortName(row));
      const conditions = row.reject_reason || [
        row.wave_height + " m", row.wave_period + " s", row.wind_speed + " km/h"
      ].join(" · ").replaceAll(".", ",");
      details.append(node("small", "", conditions));
      button.append(details, node("b", "", score(row)));
      button.onclick = () => selectSpot(map, row);
      list.append(button);
    }
    const width = Math.min(290, map.getSize().x - 52);
    L.popup({
      className: "sg-map-picker", minWidth: width, maxWidth: width,
      maxHeight: Math.min(320, map.getSize().y - 95), offset: [0, -13], autoPanPadding: [9, 15]
    }).setLatLng(coord(rows[0])).setContent(list).openOn(map);
    list.querySelector(".sg-pick").focus({ preventScroll: true });
    const close = map.getContainer().querySelector(".leaflet-popup-close-button");
    close.setAttribute("aria-label", "Zamknij wybór spotu");
  }

  function makeMarker(map, pins, rows, selected) {
    const row = rows[0], active = row.spot_id === selected;
    const card = node("div", "sg-pin " + tone(row) + (active ? " active" : ""), score(row));
    let label = row.name + ", " + (row.reject_reason || score(row));
    if (rows.length > 1) {
      card.append(node("span", "sg-pin-count", "+" + (rows.length - 1)));
      label += ". Wybierz jeden ze spotów w pobliżu (" + rows.length + ")";
    }
    const icon = L.divIcon({ className: "sg-marker", html: card.outerHTML, iconSize: [46, 46] });
    const marker = L.marker(coord(row), { icon, zIndexOffset: active ? 500 : 0 }).addTo(pins);
    const el = marker.getElement();
    el.setAttribute("role", "button");
    el.setAttribute("aria-label", label);
    el.setAttribute("aria-pressed", active);
    el.dataset.mapSpot = row.spot_id;
    const tip = row.reject_reason ? shortName(row) + " · Poza profilem" : shortName(row) + " · " + score(row);
    const below = map.latLngToContainerPoint(coord(row)).y < 100;
    marker.bindTooltip(node("span", "", tip), {
      direction: below ? "bottom" : "top", offset: [0, below ? 23 : -23], opacity: 1
    });
    function activate() {
      marker.closeTooltip();
      if (rows.length === 1) selectSpot(map, row);
      else pickNearby(map, rows, selected);
    }
    marker.on("click", activate);
    el.addEventListener("keydown", event => {
      if (event.key === "Enter" || event.key === " ") {
        event.preventDefault();
        event.stopPropagation();
        activate();
      }
    });
  }

  function renderMap(map, state) {
    const { spots, selected, names, pins } = state;
    const focused = state.focusNext || document.activeElement?.dataset.mapSpot;
    state.focusNext = null;
    pins.clearLayers();
    names.clearLayers();

    // Najpierw zarezerwuj miejsce na wybrany spot, następnie na liderów rankingu.
    const groups = [];
    const first = spots.find(r => r.spot_id === selected);
    for (const row of first ? [first, ...spots.filter(r => r !== first)] : spots) {
      const point = map.latLngToLayerPoint(coord(row));
      const group = groups.find(g => g.point.distanceTo(point) < 60);
      if (group) group.rows.push(row);
      else groups.push({ point, rows: [row] });
    }
    for (const group of groups) makeMarker(map, pins, group.rows, selected);
    if (focused) {
      const markers = map.getContainer().querySelectorAll(".sg-marker");
      Array.from(markers).find(el => el.dataset.mapSpot === focused)?.focus({ preventScroll: true });
    }

    // Napisy w polskim języku ustępują miejsca znacznikom, także po zmianie skali.
    const occupied = groups.map(g => ({ point: g.point, half: 31, height: 27 }));
    if (first) {
      const city = shortName(first).split(" – ").pop();
      const point = map.latLngToLayerPoint(coord(first)).add([0, 40]);
      if (!occupied.slice(1).some(g => g.point.distanceTo(point) < 74)) {
        const label = node("span", "", city);
        occupied.push({ point, half: city.length * 4 + 8, height: 15 });
        L.marker(coord(first), {
          interactive: false, keyboard: false,
          icon: L.divIcon({ className: "sg-spot-name", html: label.outerHTML, iconSize: [152, 20], iconAnchor: [76, -31] })
        }).addTo(pins);
      }
    }
    for (const [lat, lon, name, kind = "country"] of labels) {
      if ((kind === "town" || name === "Morze Bałtyckie") && map.getZoom() < 7) continue;
      const point = map.latLngToLayerPoint([lat, lon]);
      const half = name.length * 3.9;
      if (occupied.some(g => Math.abs(point.x - g.point.x) < half + g.half &&
        Math.abs(point.y - g.point.y) < 10 + g.height)) continue;
      occupied.push({ point, half, height: 10 });
      L.marker([lat, lon], {
        interactive: false, keyboard: false, zIndexOffset: -1000,
        icon: L.divIcon({ className: "sg-map-label " + kind, html: name, iconSize: [150, 16] })
      }).addTo(names);
    }
  }

  function init(map) {
    const state = { spots: [], names: L.layerGroup(), pins: L.layerGroup().addTo(map) };
    setupBase(map, state.names);
    map.getContainer().setAttribute("aria-label", "Mapa spotów surfingowych");
    for (const [key, title] of [["in", "Powiększ"], ["out", "Pomniejsz"]]) {
      const btn = map.getContainer().querySelector(".leaflet-control-zoom-" + key);
      btn.title = title;
      btn.setAttribute("aria-label", title);
    }
    const home = node("button", "sg-map-home");
    home.type = "button";
    home.title = "Pokaż wszystkie spoty w regionie";
    home.setAttribute("aria-label", home.title);
    home.innerHTML = '<svg width="20" height="20" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round"><circle cx="12" cy="12" r="7"/><path d="M12 2v4m0 12v4M2 12h4m12 0h4"/><circle cx="12" cy="12" r="1"/></svg>';
    home.onclick = () => fitMap(map, state);
    control(map, "topleft", home);

    const compass = node("details", "sg-map-directions");
    state.panel = node("div", "sg-map-bearings");
    compass.append(node("summary", "", "Kierunki"), state.panel);
    control(map, "bottomleft", compass);
    map.on("click popupopen", () => { compass.open = false; });
    map.on("popupclose", () => {
      map.getContainer().querySelector(".sg-marker[aria-pressed=true]")?.focus({ preventScroll: true });
      if (state.overview) fitMap(map, state);
    });
    map.on("zoomend", () => renderMap(map, state));
    map.on("resize", event => {
      compass.open = false;
      if (!event.newSize.x || !event.newSize.y) return;
      if (state.overview || !event.oldSize.x || event.newSize.x < event.oldSize.x * .75) fitMap(map, state);
    });
    map.on("dragstart zoomstart", () => { state.overview = false; });
    return state;
  }

  function fitMap(map, state) {
    if (!state.spots.length) return;
    map.closePopup();
    map.fitBounds(state.spots.map(coord), {
      paddingTopLeft: [54, 43], paddingBottomRight: [54, 104], maxZoom: 11, animate: false
    });
    state.overview = true;
  }

  window.sgRefreshMap = function (spots, selected, fit) {
    const map = this;
    const state = map.swell || (map.swell = init(map));
    const key = JSON.stringify([spots, selected]);
    if (state.key === key && !fit) return;
    const initial = !state.spots.length;
    const changed = selected !== state.selected;
    Object.assign(state, { spots, selected, key });
    if (fit) state.panel.parentElement.open = false;
    map.closePopup();
    const row = spots.find(s => s.spot_id === selected) || spots[0];
    if (row) drawDirections(state.panel, row);
    if (fit || initial) fitMap(map, state);
    else if (row && changed && !map.getBounds().pad(-0.1).contains(coord(row))) {
      map.panTo(coord(row), { animate: false });
      state.overview = false;
    }
    renderMap(map, state);
  };
})();
