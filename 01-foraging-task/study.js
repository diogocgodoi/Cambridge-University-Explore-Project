const study = (() => {
  const storageKey = "foraging-task-results";
  const query = new URLSearchParams(window.location.search);
  const participantID = query.get("PROLIFIC_PID") || "unknown";

  function saveCSV(filename, csv, { reset = false } = {}) {
    const results = reset ? {} : JSON.parse(sessionStorage.getItem(storageKey) || "{}");
    results[filename] = csv;
    sessionStorage.setItem(storageKey, JSON.stringify(results));
  }

  function goTo(page) {
    window.location.assign(page + window.location.search);
  }

  function addQuitButton() {
    const button = document.createElement("button");
    button.type = "button";
    button.textContent = "Quit";
    button.style.cssText = "position:fixed;top:1rem;right:1rem;z-index:10000";
    button.addEventListener("click", () => {
      if (window.confirm("Quit the study and discard the results in this tab?")) {
        sessionStorage.removeItem(storageKey);
        window.location.replace("Intro_Experiment.html" + window.location.search);
      }
    });
    document.body.append(button);
    return button;
  }

  function csvRow(values) {
    return values.map((value) => {
      const text = String(value ?? "");
      return /[",\r\n]/.test(text) ? '"' + text.replaceAll('"', '""') + '"' : text;
    }).join(",");
  }

  function showDownloads(container) {
    const results = JSON.parse(sessionStorage.getItem(storageKey) || "{}");
    for (const [filename, csv] of Object.entries(results)) {
      const link = document.createElement("a");
      link.download = filename;
      link.href = URL.createObjectURL(new Blob([csv], { type: "text/csv" }));
      link.textContent = filename;
      const item = document.createElement("li");
      item.append(link);
      container.append(item);
    }
  }

  return { participantID, saveCSV, goTo, addQuitButton, csvRow, showDownloads };
})();
