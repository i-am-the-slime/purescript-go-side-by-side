import data from "../dist/data.json";

document.getElementById("data").textContent = JSON.stringify(data);
await import("./entry.js");
