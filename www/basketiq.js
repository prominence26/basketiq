(() => {
  const root = document.documentElement;
  const systemTheme = window.matchMedia("(prefers-color-scheme: dark)");
  const read = key => { try { return localStorage.getItem(key); } catch { return null; } };
  const save = (key, value) => { try { localStorage.setItem(key, value); } catch {} };
  const pages = ["overview", "recommendations", "benchmark", "validation"];
  let theme = read("basketiq-theme") || "light";
  let connected = false;
  const byId = id => document.getElementById(id);
  // Plotly charts drawn while hidden (another page, a closed "Show details") need a resize once visible.
  const resizeCharts = scope => {
    if (!window.Plotly || !window.Plotly.Plots) return;
    (scope || document).querySelectorAll(".js-plotly-plot").forEach(graph => {
      if (graph.offsetWidth) window.Plotly.Plots.resize(graph);
    });
  };
  const applyTheme = () => {
    const dark = theme === "dark" || (theme === "system" && systemTheme.matches);
    root.dataset.bsTheme = dark ? "dark" : "light";
    root.dataset.iqTheme = dark ? "dark" : "light";
    byId("iq-theme")?.setAttribute("aria-pressed", String(dark));
    document.querySelector('meta[name="theme-color"]')?.setAttribute("content", dark ? "#0a0a0a" : "#f4f4f5");
    if (connected) Shiny.setInputValue("iq_theme", dark ? "dark" : "light");
  };
  applyTheme();
  const markPage = page => {
    document.querySelectorAll(".iq-tab").forEach(tab => {
      const current = tab.id === "nav_" + page;
      tab.classList.toggle("active", current);
      if (current) tab.setAttribute("aria-current", "page");
      else tab.removeAttribute("aria-current");
    });
    root.dataset.iqPage = page;
  };
  // Each page has its own address (#recommendations), so links can be shared and Back works.
  const pageFromHash = () => {
    const page = location.hash.slice(1);
    return pages.includes(page) ? page : "overview";
  };
  const show = page => {
    if (root.dataset.iqPage === page) return;
    byId("nav_" + page)?.click();
  };
  document.addEventListener("DOMContentLoaded", () => {
    markPage(pageFromHash());
    systemTheme.addEventListener("change", applyTheme);
    byId("iq-theme").addEventListener("click", () => {
      theme = root.dataset.iqTheme === "dark" ? "light" : "dark";
      save("basketiq-theme", theme);
      applyTheme();
    });
    document.addEventListener("click", event => {
      const link = event.target.closest(".iq-tab, a[data-iq-page], button[data-iq-page]"); // not <html>, which also carries data-iq-page
      if (!link) return;
      event.preventDefault();
      const page = link.classList.contains("iq-tab") ? link.id.slice(4) : link.dataset.iqPage;
      if (!link.classList.contains("iq-tab")) { byId("nav_" + page)?.click(); return; }
      if (location.hash !== "#" + page) history.pushState(null, "", "#" + page);
      markPage(page);
      window.scrollTo(0, 0);
    });
    window.addEventListener("popstate", () => show(pageFromHash()));
    document.addEventListener("toggle", event => {
      if (event.target.matches("details[open]")) requestAnimationFrame(() => resizeCharts(event.target));
    }, true);
    $(document).on("shiny:connected", () => {
      connected = true;
      applyTheme();
      const page = pageFromHash();
      root.dataset.iqPage = "";
      if (page !== "overview") setTimeout(() => show(page), 0); else markPage(page);
    });
    $(document).on("shiny:disconnected", () => { connected = false; });
    $(document).on("shown.bs.tab", () => resizeCharts());
    Shiny.addCustomMessageHandler("iq-page", page => { markPage(page); });
  });
})();
