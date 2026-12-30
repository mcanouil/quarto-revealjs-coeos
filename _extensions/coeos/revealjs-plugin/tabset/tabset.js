/**
 * @module RevealJsTabset
 * @version 1.3.0
 * @license MIT
 * @copyright 2026 Mickaël Canouil
 * @author Mickaël Canouil
 */

window.RevealJsTabset = function () {
  return {
    id: "RevealJsTabset",
    init: function (deck) {
      const TRIGGER_CLASS = "panel-tabset-fragment";
      const SKIP_PDF_CLONE_ATTR = "data-tabset-skip-pdf-clone";
      const INITIAL_TAB_ATTR = "data-tab-active";

      /**
       * Get the tab links of a tabset, without those of a nested tabset.
       * @param {Element} tabset The tabset container element.
       * @returns {Element[]} Tab links.
       */
      function getTabLinks(tabset) {
        return Array.from(tabset.querySelectorAll(":scope > ul.panel-tabset-tabby > li > a"));
      }

      /**
       * Get the tab panes of a tabset, without those of a nested tabset.
       * @param {Element} tabset The tabset container element.
       * @returns {Element[]} Tab panes.
       */
      function getTabPanes(tabset) {
        return Array.from(tabset.querySelectorAll(":scope > .tab-content > div"));
      }

      /**
       * Parse a non-negative integer attribute value, returning a fallback when the value
       * is missing, empty, or out of range.
       * @param {string|null|undefined} value The raw attribute value.
       * @param {number} max Exclusive upper bound (typically tab count).
       * @param {number} fallback Value to return when parsing fails or is out of range.
       * @returns {number} A safe integer index within [0, max).
       */
      function parseIndex(value, max, fallback) {
        if (value === null || value === undefined || value === "") return fallback;
        const parsed = parseInt(value, 10);
        if (isNaN(parsed) || parsed < 0 || parsed >= max) return fallback;
        return parsed;
      }

      /**
       * Apply ARIA roles to a tabset so assistive technology recognises the structure.
       * @param {Element} tabset The tabset container element.
       */
      function applyAriaRoles(tabset) {
        const tablist = tabset.querySelector(":scope > ul.panel-tabset-tabby");
        if (tablist) {
          tablist.setAttribute("role", "tablist");
          const tabItems = tablist.querySelectorAll(":scope > li");
          tabItems.forEach(function (li) {
            li.setAttribute("role", "presentation");
            const link = li.querySelector("a");
            if (link) {
              link.setAttribute("role", "tab");
              if (!link.hasAttribute("aria-selected")) {
                link.setAttribute("aria-selected", "false");
              }
            }
          });
        }
        getTabPanes(tabset).forEach(function (pane) {
          pane.setAttribute("role", "tabpanel");
          pane.setAttribute("tabindex", "0");
        });
      }

      function isStepped(tabset) {
        return getTabLinks(tabset).length > 1;
      }

      /**
       * Get the fragments and stepped tabsets of a container, in document order,
       * without those that belong to a stepped tabset inside it.
       */
      function itemsOf(container) {
        return Array.from(container.querySelectorAll(".fragment, .panel-tabset")).filter(function (el) {
          if (el.classList.contains("panel-tabset") && !isStepped(el)) {
            return el.classList.contains("fragment");
          }
          for (let up = el.parentElement; up && up !== container; up = up.parentElement) {
            if (up.classList.contains("panel-tabset") && isStepped(up)) return false;
          }
          return true;
        });
      }

      /**
       * Group items as Reveal.js orders them: explicit indices first, ascending,
       * equal values together, then one group for each element without an index.
       */
      function orderGroups(items) {
        const indexed = new Map();
        const unindexed = [];
        items.forEach(function (el) {
          const index = parseInt(el.getAttribute("data-fragment-index"), 10);
          if (Number.isNaN(index)) {
            unindexed.push([el]);
          } else {
            if (!indexed.has(index)) indexed.set(index, []);
            indexed.get(index).push(el);
          }
        });
        return Array.from(indexed.keys())
          .sort(function (a, b) {
            return a - b;
          })
          .map(function (key) {
            return indexed.get(key);
          })
          .concat(unindexed);
      }

      function makeTrigger(tabset, step) {
        const trigger = document.createElement("div");
        trigger.className = TRIGGER_CLASS + " fragment";
        trigger.dataset.tabIndex = step;
        trigger.style.display = "none";
        trigger.setAttribute("aria-hidden", "true");
        tabset.appendChild(trigger);
        return trigger;
      }

      function expandTabset(tabset) {
        const groups = [];
        if (tabset.classList.contains("fragment")) {
          groups.push([tabset]);
          tabset.querySelectorAll(":scope > .tab-content").forEach(function (content) {
            content.classList.remove("fragment");
            content.removeAttribute("data-fragment-index");
          });
        }
        getTabPanes(tabset).forEach(function (pane, step) {
          if (step > 0) groups.push([makeTrigger(tabset, step)]);
          groups.push(...expandGroups(orderGroups(itemsOf(pane))));
        });
        return groups;
      }

      function expandGroups(groups) {
        return groups.flatMap(function (group) {
          const only = group.length === 1 ? group[0] : null;
          return only && only.classList.contains("panel-tabset") && isStepped(only)
            ? expandTabset(only)
            : [group];
        });
      }

      function visibleStep(tabset) {
        let step = 0;
        tabset.querySelectorAll(":scope > ." + TRIGGER_CLASS + ".visible").forEach(function (trigger) {
          step = Math.max(step, parseInt(trigger.dataset.tabIndex, 10));
        });
        return step;
      }

      function initialTab(tabset) {
        return parseIndex(tabset.getAttribute(INITIAL_TAB_ATTR), getTabLinks(tabset).length, 0);
      }

      function syncTabs() {
        const slide = deck.getCurrentSlide();
        if (!slide || deck.isPrintView() || deck.getConfig().fragments === false) return;
        slide.querySelectorAll(".panel-tabset").forEach(function (tabset) {
          if (!isStepped(tabset)) return;
          const link = getTabLinks(tabset)[visibleStep(tabset) || initialTab(tabset)];
          if (link.getAttribute("aria-selected") !== "true") link.click();
        });
      }

      // The slides are numbered here, before Reveal.js gives each fragment an index.
      const leafSlides = Array.from(deck.getRevealElement().querySelectorAll(".slides section")).filter(
        function (slide) {
          return !slide.querySelector("section");
        },
      );
      leafSlides.forEach(function (slide) {
        if (!Array.from(slide.querySelectorAll(".panel-tabset")).some(isStepped)) return;
        expandGroups(orderGroups(itemsOf(slide))).forEach(function (group, index) {
          group.forEach(function (el) {
            el.setAttribute("data-fragment-index", index);
          });
        });
      });

      function prepareTabsets() {
        document.querySelectorAll(".reveal .slides section .panel-tabset").forEach(function (tabset) {
          if (getTabLinks(tabset).length === 0) {
            console.warn(
              "RevealJsTabset: encountered an empty .panel-tabset; skipping.",
              tabset,
            );
            return;
          }

          applyAriaRoles(tabset);

          const initialTabIndex = initialTab(tabset);
          if (initialTabIndex > 0) {
            getTabLinks(tabset)[initialTabIndex].click();
          }
        });
        syncTabs();
      }

      // Tabby starts on DOMContentLoaded, which can come after the Reveal.js ready event.
      deck.on("ready", function () {
        if (document.readyState !== "loading") {
          prepareTabsets();
          return;
        }
        document.addEventListener("DOMContentLoaded", function () {
          setTimeout(prepareTabsets, 0);
        });
      });

      ["slidechanged", "fragmentshown", "fragmenthidden"].forEach(function (name) {
        deck.on(name, syncTabs);
      });

      // The attribute opts out unless its value is false, no, off or 0.
      function skipsPdfClone(slide) {
        if (!slide.hasAttribute(SKIP_PDF_CLONE_ATTR)) return false;
        const value = slide.getAttribute(SKIP_PDF_CLONE_ATTR).trim().toLowerCase();
        return ["false", "no", "off", "0"].indexOf(value) === -1;
      }

      /**
       * Update tab link and pane states for a given active tab index.
       * @param {Element} tabset The tabset container element.
       * @param {number} activeTabIndex The index of the tab to activate.
       */
      function updateTabState(tabset, activeTabIndex) {
        getTabLinks(tabset).forEach(function (link, index) {
          const li = link.parentElement;
          const isActive = index === activeTabIndex;

          li.classList.toggle("active", isActive);
          link.setAttribute("aria-selected", isActive ? "true" : "false");
          link.setAttribute("tabindex", isActive ? "0" : "-1");
        });

        getTabPanes(tabset).forEach(function (panel, index) {
          const isActive = index === activeTabIndex;

          panel.classList.toggle("active", isActive);
          panel.style.display = isActive ? "block" : "none";
          if (isActive) {
            panel.removeAttribute("hidden");
          } else {
            panel.setAttribute("hidden", "");
          }
        });
      }

      /**
       * Strip element IDs from a cloned subtree so that duplicates do not appear in
       * the live document.
       * Tabby and Reveal selectors that depend on a unique id break otherwise.
       * Print/PDF output only needs visual fidelity, so removing the id is safe.
       * @param {Element} root The cloned subtree root.
       */
      function stripIds(root) {
        if (root.id) root.removeAttribute("id");
        const ided = root.querySelectorAll("[id]");
        ided.forEach(function (element) {
          element.removeAttribute("id");
        });
      }

      /**
       * Handle PDF export mode.
       * When `pdfSeparateFragments` is enabled, update tab visibility based on the
       * visible fragments.
       * Otherwise, clone each tabset slide once for each tab step, so every tab
       * appears on its own PDF page without affecting other fragments in the deck.
       * Slides carrying `data-tabset-skip-pdf-clone` opt out of cloning.
       */
      deck.on("pdf-ready", function () {
        const separateFragments = deck.getConfig().pdfSeparateFragments !== false;
        const slides = Array.from(document.querySelectorAll(".reveal .slides section")).filter(
          function (slide) {
            return !slide.querySelector("section");
          },
        );

        slides.forEach(function (slide) {
          const tabsets = Array.from(slide.querySelectorAll(".panel-tabset")).filter(isStepped);
          if (tabsets.length === 0) return;

          if (separateFragments) {
            tabsets.forEach(function (tabset) {
              updateTabState(tabset, visibleStep(tabset));
            });
            return;
          }

          tabsets.forEach(function (tabset) {
            updateTabState(tabset, 0);
          });
          if (skipsPdfClone(slide)) return;

          const triggers = Array.from(slide.querySelectorAll("." + TRIGGER_CLASS));
          const order = [...triggers.keys()].sort(function (a, b) {
            return triggers[a].dataset.fragmentIndex - triggers[b].dataset.fragmentIndex;
          });

          let previous = slide.closest(".pdf-page") || slide;
          order.forEach(function (position) {
            const clone = previous.cloneNode(true);
            stripIds(clone);
            const trigger = clone.querySelectorAll("." + TRIGGER_CLASS)[position];
            updateTabState(trigger.parentElement, parseInt(trigger.dataset.tabIndex, 10));
            previous.after(clone);
            previous = clone;
          });
        });
      });
    },
  };
};
