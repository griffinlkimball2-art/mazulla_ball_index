// Click a column heading to sort the leaderboard. Click it again to reverse.
const table = document.querySelector(".board");
const body = table.tBodies[0];
const headers = [...table.tHead.rows[1].cells];

function sortBy(column, direction) {
  const value = (row) => row.cells[column].dataset.value;
  const isText = isNaN(value(body.rows[0]));
  const rows = [...body.rows].sort((a, b) => {
    const order = isText
      ? value(a).localeCompare(value(b))
      : value(a) - value(b);
    return direction === "ascending" ? order : -order;
  });
  body.append(...rows); // moves the existing rows into their new order

  headers.forEach((th, i) => {
    if (i === column) th.setAttribute("aria-sort", direction);
    else th.removeAttribute("aria-sort");
  });
}

headers.forEach((th, column) => {
  th.querySelector("button").addEventListener("click", () => {
    const current = th.getAttribute("aria-sort");
    // Numbers start highest first. Team names and rank start from the top.
    const first = column < 2 ? "ascending" : "descending";
    const other = first === "ascending" ? "descending" : "ascending";
    sortBy(column, current === first ? other : first);
  });
});

headers.at(-1).setAttribute("aria-sort", "descending"); // the page loads ranked by MBI
