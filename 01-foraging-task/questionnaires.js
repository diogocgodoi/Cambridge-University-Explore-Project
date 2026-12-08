document.addEventListener("DOMContentLoaded", () => {
  const quitButton = study.addQuitButton();

  const prolificID = study.participantID;

  // ------------------ Pages ------------------
  const pages = [
    "BDI-Page",
    "BAI-Page",
    "SHAPS-Page",
    "RRS-10-Page",
    "IUS-12-Page",
  ];
  let currentPage = 0;
  const allResponses = {}; // store all scale responses

  const showPage = (index) => {
    pages.forEach((id, i) => {
      document.getElementById(id).style.display =
        i === index ? "block" : "none";
    });
  };
  showPage(currentPage);

  const nextButtons = {
    "BDI-Page": document.getElementById("button-bdi"),
    "BAI-Page": document.getElementById("button-bai"),
    "SHAPS-Page": document.getElementById("button-shaps"),
    "RRS-10-Page": document.getElementById("button-rrs-10"),
    "IUS-12-Page": document.getElementById("button-ius-12"),
  };

  // ------------------ Validation ------------------
  // const validateForm = (formId) => {
  //   const form = document.getElementById(formId);
  //   const radioNames = [...form.querySelectorAll("input[type='radio']")].map(
  //     (r) => r.name
  //   );
  //   const uniqueNames = [...new Set(radioNames)];

  //   for (let name of uniqueNames) {
  //     if (!form.querySelector(`input[name="${name}"]:checked`)) {
  //       alert("Please answer all questions on this page before continuing.");
  //       return false;
  //     }
  //   }
  //   return true;
  // };

  // ------------------ Collect responses ------------------
  // ------------------ Collect responses ------------------
  const collectResponses = (formId) => {
    const form = document.getElementById(formId);
    const inputs = form.querySelectorAll("input[type='radio']:checked");
    let responses = { participantID: prolificID };
    inputs.forEach((input) => {
      // Add underscore between scale and question name
      responses[`${input.name}`] = input.value;
    });
    return responses;
  };

  // ------------------ Page Navigation ------------------
  Object.keys(nextButtons).forEach((pageId) => {
    nextButtons[pageId].addEventListener("click", () => {
      // if (!validateForm(pageId)) return;

      // Collect responses
      const responses = collectResponses(pageId);
      Object.assign(allResponses, responses);

      currentPage++;
      if (currentPage < pages.length) {
        showPage(currentPage);
        window.scrollTo({ top: 0 });
      } else {
        const csv = [
          study.csvRow(Object.keys(allResponses)),
          study.csvRow(Object.values(allResponses)),
        ].join("\n");
        study.saveCSV(`${prolificID}_questionnaires.csv`, csv);
        showPage(currentPage);
        quitButton.remove();
        study.showDownloads(document.getElementById("result-downloads"));
        document.getElementById("study-complete").hidden = false;
        window.scrollTo({ top: 0 });
      }
    });
  });
});
