<%
// Renders the home page schedule from the front matter of each weekly page.
const row = (item) => {
  const slides = item.slides ? `[🖥️ Slides](/slides/${item.slides.file})` : "—";
  const exercise = item.exercise ? `[🛠️ ${item.exercise.title}](/exercises/${item.exercise.file})` : "—";
  return `| [${item.order}](${item.path}) | ${item.date} | ${item.subtitle} | ${slides} | ${exercise} |`;
};
%>
| Week | Date | Topic | Slides | Exercise |
|:----:|:-----|:------|:------:|:--------:|
<%= items.map(row).join("\n") %>
