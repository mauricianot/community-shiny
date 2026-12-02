document.addEventListener("DOMContentLoaded", function () {

  /* =========================
     MENU INITIALIZATION
  ========================= */

  function initializeMenus() {

    const menus = document.querySelectorAll(".menu-item");

    if (!menus.length) return;

    // Open only the first menu by default
    menus.forEach(function (menu, index) {

      const isFirst = index === 0;

      menu.classList.toggle("open", isFirst);

      const icon = menu.querySelector(".menu-icon");

      if (icon) {
        icon.src = isFirst
          ? "img/icons/up.png"
          : "img/icons/down.png";
      }

    });

    if (window.Shiny) {
      Shiny.setInputValue(
        "activeSubmenuOpen",
        "submenu_opened",
        { priority: "event" }
      );
    }

  }


  /* =========================
     MAIN MENU TOGGLE
  ========================= */

  document.addEventListener("click", function (e) {

    const header = e.target.closest(".menu-header");

    if (!header) return;

    const parent = header.closest(".menu-item");

    if (!parent) return;

    const isOpen = parent.classList.contains("open");

    parent.classList.toggle("open", !isOpen);

    const icon = header.querySelector(".menu-icon");

    if (icon) {
      icon.src = isOpen
        ? "img/icons/down.png"
        : "img/icons/up.png";
    }

    if (window.Shiny) {
      Shiny.setInputValue(
        "activeSubmenuOpen",
        isOpen ? "submenu_closed" : "submenu_opened",
        { priority: "event" }
      );
    }

  });


  /* =========================
     SUBMENU SELECTION
  ========================= */

  document.addEventListener("click", function (e) {

    const submenu = e.target.closest(".submenu");

    if (!submenu) return;

    const label = submenu.getAttribute("data-label");

    if (window.Shiny) {
      Shiny.setInputValue(
        "activeSubmenuSelected",
        submenu.id,
        { priority: "event" }
      );

      Shiny.setInputValue(
        "submenu_clicked",
        label,
        { priority: "event" }
      );
    }

    document.querySelectorAll(".submenu")
      .forEach(function (s) {
        s.classList.remove("active");
      });

    submenu.classList.add("active");

  });


  /* =========================
     SHINY DYNAMIC UI
  ========================= */

  const observer = new MutationObserver(function () {

    const firstMenu = document.querySelector(".menu-item");

    if (firstMenu && !firstMenu.dataset.initialized) {

      initializeMenus();

      document.querySelectorAll(".menu-item")
        .forEach(function (menu) {
          menu.dataset.initialized = "true";
        });

    }

  });

  observer.observe(document.body, {
    childList: true,
    subtree: true
  });

  initializeMenus();

});