// www/ui_extras.js — Przełącznik motywu (Piaskowy / Ciemny Ocean) + Interaktywny symulator kąta wiatru

(function () {
  function applyTheme(theme) {
    var mode = theme === "dark" ? "dark" : "light";
    document.documentElement.setAttribute("data-theme", mode);
    document.documentElement.setAttribute("data-bs-theme", mode);
    if (document.body) {
      document.body.setAttribute("data-theme", mode);
    }
    try {
      localStorage.setItem("swell_gear_theme", mode);
    } catch (e) {}

    var icon = document.getElementById("sgThemeIcon");
    var lbl = document.getElementById("sgThemeLabel");
    if (icon) icon.textContent = mode === "dark" ? "\uD83C\uDF19" : "\u2600\uFE0F";
    if (lbl) lbl.textContent = mode === "dark" ? "Ocean" : "Piaskowy";
  }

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
      desc = "Wiatr wieje zza plec\u00f3w surfera w stron\u0119 oceanu (r\u00f3\u017cnica \u2264 45\u00b0). Wyg\u0142adza lico fali \u2014 warunki idealne!";
    } else if (delta <= 135) {
      label = "Cross-shore (boczny)";
      color = "#D97706";
      desc = "Wiatr wieje wzd\u0142u\u017c wybrze\u017ca (45\u00b0\u2013135\u00b0). Przy umiarkowanej sile warunki pozostaj\u0105 dobre.";
    }

    degEl.textContent = deg + "\u00b0 (" + degToCompass(deg) + ")";
    badge.textContent = label;
    badge.style.background = color + "22";
    badge.style.color = color;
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

  // Natychmiastowe odtworzenie motywu przed pełnym załadowaniem strony
  var initialTheme = "light";
  try {
    var params = new URLSearchParams(window.location.search);
    initialTheme = params.get("theme") || localStorage.getItem("swell_gear_theme") || "light";
  } catch (e) {}
  applyTheme(initialTheme);

  // Delegacja zdarzeń — działa zawsze, nawet po przebudowie DOM przez Shiny/bslib
  document.addEventListener("click", function (e) {
    var btn = e.target && e.target.closest ? e.target.closest("#sgThemeToggleBtn") : null;
    if (btn) {
      e.preventDefault();
      var cur = document.documentElement.getAttribute("data-theme") || "light";
      applyTheme(cur === "light" ? "dark" : "light");
    }
  });

  document.addEventListener("input", function (e) {
    if (e.target && e.target.id === "sgDemoWindSlider") {
      updateDemoWind(parseInt(e.target.value, 10) || 0);
    }
  });

  document.addEventListener("DOMContentLoaded", function () {
    applyTheme(document.documentElement.getAttribute("data-theme") || initialTheme);
    var slider = document.getElementById("sgDemoWindSlider");
    if (slider) {
      updateDemoWind(parseInt(slider.value, 10) || 90);
    }
  });
})();
