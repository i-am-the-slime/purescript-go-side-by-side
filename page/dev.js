const data = await fetch("/dist/data.json", { cache: "no-store" }).then(response => response.text());
document.getElementById("data").textContent = data;
await import("./entry.js");
