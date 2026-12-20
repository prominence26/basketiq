// Light motion for BasketIQ: GSAP (title words, receipt print-in, card reveal) + Lenis smooth scroll.
// Everything is skipped when the visitor asks for reduced motion, or when a CDN script failed to load.
(() => {
  const reduce = window.matchMedia("(prefers-reduced-motion: reduce)");
  const ready = () => window.gsap && window.ScrollTrigger && window.SplitText && !reduce.matches;
  const ease = "expo.out";
  let lenis = null;

  const titleIn = scope => {
    const title = scope?.querySelector("h1");
    if (!title || !title.offsetParent) return;
    if (!title._split) title._split = SplitText.create(title, { type: "words", mask: "words" });
    gsap.fromTo(title._split.words, { yPercent: 110 }, { yPercent: 0, duration: .7, ease, stagger: .04, overwrite: true });
  };

  // The receipt prints line by line and its big figure counts up from zero.
  const printReceipt = root => {
    const receipt = root?.querySelector(".iq-receipt");
    if (!receipt) return;
    const figure = receipt.querySelector(".iq-receipt-top-figure");
    const target = figure?.textContent.endsWith("%") ? parseInt(figure.textContent, 10) : NaN; // only percentages count up
    if (figure && Number.isFinite(target)) {
      const counter = { value: 0 };
      gsap.to(counter, { value: target, duration: .9, ease, onUpdate: () => { figure.textContent = Math.round(counter.value) + "%"; } });
    }
    gsap.from(receipt.querySelectorAll(".iq-receipt-head, .iq-receipt-top, li"),
      { y: 8, autoAlpha: 0, duration: .45, ease, stagger: .035, clearProps: "transform,opacity,visibility" });
  };

  const reveal = root => {
    const items = [...(root || document).querySelectorAll(".iq-reveal:not([data-revealed])")];
    if (!items.length) return;
    items.forEach(item => item.setAttribute("data-revealed", ""));
    ScrollTrigger.batch(items, {
      once: true, start: "top 92%",
      onEnter: batch => gsap.from(batch, { y: 16, autoAlpha: 0, duration: .6, ease, stagger: .08, clearProps: "transform,opacity,visibility" })
    });
  };

  document.addEventListener("DOMContentLoaded", () => {
    if (!ready()) return;
    gsap.registerPlugin(ScrollTrigger, SplitText);
    if (window.Lenis) {
      lenis = new Lenis({ autoRaf: true, prevent: node => !!node.closest(".iq-receipt ol, .selectize-dropdown, .dataTables_wrapper") });
      lenis.on("scroll", ScrollTrigger.update);
    }
    const activePane = () => document.querySelector(".tab-pane.active");
    document.fonts?.ready.then(() => { titleIn(activePane()); reveal(activePane()); });

    // A page opened from the tabs: replay its title and reveal its blocks.
    $(document).on("shown.bs.tab", () => requestAnimationFrame(() => {
      lenis?.scrollTo(0, { immediate: true });
      ScrollTrigger.refresh();
      titleIn(activePane());
      reveal(activePane());
    }));
    // New server output: animate the receipt and any cards that just arrived.
    $(document).on("shiny:value", event => setTimeout(() => {
      const el = event.target;
      if (!el || !el.offsetParent) return;
      if (/receipt$|example$/.test(event.name)) printReceipt(el);
      reveal(el);
    }, 0));
  });
})();
