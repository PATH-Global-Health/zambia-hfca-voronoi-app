(() => {
  const key = "hfca-voronoi-recovery-v1";
  const maxAgeMs = 7 * 24 * 60 * 60 * 1000;

  function read() {
    try {
      const value = JSON.parse(localStorage.getItem(key));
      const age = Date.now() - Date.parse(value?.created_at);
      if (value?.version !== 1 || !Number.isFinite(age) || age < -3600000 || age > maxAgeMs) {
        localStorage.removeItem(key);
        return null;
      }
      return value;
    } catch (_) {
      localStorage.removeItem(key);
      return null;
    }
  }

  function announce() {
    const value = read();
    Shiny.setInputValue("recovery_available", value ? {
      available: true,
      created_at: value.created_at,
      row_count: value.row_count
    } : { available: false }, { priority: "event" });
  }

  document.addEventListener("shiny:connected", announce);

  Shiny.addCustomMessageHandler("hfca-recovery-save", value => {
    try {
      localStorage.setItem(key, JSON.stringify(value));
      announce();
    } catch (_) {
      Shiny.setInputValue("recovery_error", Date.now(), { priority: "event" });
    }
  });

  Shiny.addCustomMessageHandler("hfca-recovery-load", _message => {
    const value = read();
    if (value) Shiny.setInputValue("recovery_restore", value, { priority: "event" });
    else announce();
  });

  Shiny.addCustomMessageHandler("hfca-recovery-clear", _message => {
    localStorage.removeItem(key);
    announce();
  });
})();
