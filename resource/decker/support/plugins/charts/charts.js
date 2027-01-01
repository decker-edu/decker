/*****************************************************************
 ** Author: Asvin Goel, goel@telematique.eu
 **
 ** csv2chart.js is a plugin for reveal.js allowing to integrate
 ** Chart.js in reveal.js
 **
 ** Version: 0.2
 **
 ** License: MIT license (see LICENSE.md)
 **
 ******************************************************************/

// let chartjs properly handle Reveals zoom
import "./plugin-csszoom.js";

// reference to Reveal deck
let Reveal;

// chart config options
const printMode = /print-pdf/i.test(window.location.search);
let chartConfig;
let pixelRatio = 1;

// chart types, each selected by the class <type>-chart on a code block
const TYPES = [
  "bar",
  "horizontalBar",
  "stackedBar",
  "line",
  "radar",
  "doughnut",
  "pie",
  "polarArea",
];

// color palette: when not defined in chart config, use deck palette
// NOTE: colors have to be specified in hex form as #RRGGBB
// NOTE: color plugin of Chart.js has to be turned off explicitly for
//       this to work: chart.defaults.plugins.colors.enabled=false
const palette = Decker.meta?.chart?.colors;
function getColorRGB(i) {
  return palette[i % palette.length];
}
function getColorRGBA(i) {
  return palette[i % palette.length] + "99";
}

// parses a JSON config comment; reports errors with the chart's slide
function parseJSON(str, canvas) {
  try {
    return JSON.parse(str);
  } catch (e) {
    const idx = Reveal.getIndices(canvas.closest("section"));
    console.log("chart error on slide " + idx.h + "." + idx.v + ":\n" + e);
    console.log(str);
    return null;
  }
}

/*
 * Recursively merge properties of obj2 into obj1
 */
function mergeRecursive(obj1, obj2) {
  for (const p in obj2) {
    if (
      obj1[p] !== null &&
      typeof obj1[p] === "object" &&
      typeof obj2[p] === "object"
    ) {
      obj1[p] = mergeRecursive(obj1[p], obj2[p]);
    } else {
      obj1[p] = obj2[p];
    }
  }
  return obj1;
}

// CSV value to number; empty cells become null (a gap in the chart)
function parseValue(value) {
  return value.trim() === "" ? null : Number(value);
}

function createChart(canvas, CSV, comments) {
  canvas.chart = null;
  const type = canvas.getAttribute("data-chart");
  const chartOptions = { responsive: true };
  const chartData = { labels: null, datasets: [] };

  // config from <!-- {...} --> comments
  for (const comment of comments) {
    const config = parseJSON(
      comment.replace(/^<!--/, "").replace(/-->$/, ""),
      canvas
    );
    if (config?.data) mergeRecursive(chartData, config.data);
    if (config?.options) mergeRecursive(chartOptions, config.options);
  }

  // title
  if (canvas.hasAttribute("data-title")) {
    mergeRecursive(chartOptions, {
      plugins: {
        title: { display: true, text: canvas.getAttribute("data-title") },
      },
    });
  }

  // width & height given -> fill the container
  if (canvas.parentElement.style.width && canvas.parentElement.style.height) {
    chartOptions.maintainAspectRatio = false;
  }

  const lines = CSV.split(/\r?\n/).filter((v) => v.trim() !== "");

  // if labels are not defined, get them from first line
  if (chartData.labels === null && lines.length > 0) {
    chartData.labels = lines.shift().split(",").map((l) => l.trim());
  }

  // get data values: each line is a dataset, its first entry the label
  lines.forEach((line, j) => {
    const values = line.split(",");
    const dataset = (chartData.datasets[j] ??= {});
    dataset.label = values.shift().trim();
    dataset.data = values.map(parseValue);
  });

  // dataset options per chart type from the deck's chart config
  const config = chartConfig[type];
  if (config) {
    chartData.datasets.forEach((dataset, j) => {
      for (const attrname in config) {
        if (!dataset[attrname])
          dataset[attrname] = config[attrname][j % config[attrname].length];
      }
    });
  }

  // assign colors (unless they are specified already)
  // and only if color-plugin of Chart.js is disabled
  if (palette) {
    chartData.datasets.forEach((dataset, i) => {
      if (dataset.backgroundColor || dataset.borderColor) return;
      switch (type) {
        // one color per dataset (solid border, solid fill)
        case "bar":
        case "stackedBar":
        case "horizontalBar":
          dataset.borderColor = getColorRGB(i);
          dataset.backgroundColor = getColorRGB(i);
          break;

        // one color per dataset (solid border, semi-transparent fill)
        case "line":
        case "radar":
          dataset.borderColor = getColorRGB(i);
          dataset.backgroundColor = getColorRGBA(i);
          break;

        // many colors per dataset (no border, solid fill)
        case "doughnut":
        case "pie":
          dataset.backgroundColor = dataset.data.map((_, k) =>
            getColorRGB(i + k)
          );
          break;

        // many colors per dataset (no border, semi-transparent fill)
        case "polarArea":
          dataset.backgroundColor = dataset.data.map((_, k) =>
            getColorRGBA(i + k)
          );
          break;
      }
    });
  }

  // non-filled or filled chart?
  if (canvas.hasAttribute("data-nofill"))
    chartData.datasets.forEach((dataset) => (dataset.fill = false));
  if (canvas.hasAttribute("data-fill"))
    chartData.datasets.forEach((dataset) => (dataset.fill = true));

  // horizontal and stacked bar charts are bar charts with options
  let chartType = type;
  if (type === "horizontalBar") {
    chartType = "bar";
    chartOptions.indexAxis = "y";
  }
  if (type === "stackedBar") {
    chartType = "bar";
    mergeRecursive(chartOptions, {
      scales: { x: { stacked: true }, y: { stacked: true } },
    });
  }

  // log-scale on the value axis (note: log-log doesn't work, since entries
  // are always equally spaced on the index axis)
  if (canvas.hasAttribute("data-log")) {
    const valueAxis = chartOptions.indexAxis === "y" ? "x" : "y";
    mergeRecursive(chartOptions, {
      scales: { [valueAxis]: { type: "logarithmic" } },
    });
  }

  chartOptions.devicePixelRatio = pixelRatio;

  // don't animate (to be sure)
  if (printMode) chartOptions.animation = false;

  canvas.chart = new Chart(canvas.getContext("2d"), {
    type: chartType,
    data: chartData,
    options: chartOptions,
  });
}

// Replaces the chart code blocks (pre.<type>-chart) by canvas elements. The
// chart definition is kept as text in canvas.chartSource.
function convertCodeBlocks() {
  const selectors = TYPES.map((type) => `pre.${type}-chart`).join();

  for (const pre of document.querySelectorAll(selectors)) {
    const fig = pre.parentElement;

    // enclosing container (for setting size)
    const container = document.createElement("div");
    container.classList.add("chart-container");
    container.style.position = "relative";
    container.style.margin = "auto";

    const canvas = document.createElement("canvas");
    const type = TYPES.find((type) => pre.classList.contains(type + "-chart"));
    canvas.setAttribute("data-chart", type);

    if (pre.hasAttribute("data-title"))
      canvas.setAttribute("data-title", pre.getAttribute("data-title"));

    // width is defined on the enclosing figure element, which already has
    // that size: fill it
    if (fig.style.width && fig.style.width !== "auto")
      container.style.width = "100%";

    // height is defined on pre element
    if (pre.style.height && pre.style.height !== "auto")
      container.style.height = pre.style.height;

    if (pre.classList.contains("nofill")) canvas.setAttribute("data-nofill", "");
    if (pre.classList.contains("fill")) canvas.setAttribute("data-fill", "");
    if (pre.classList.contains("log")) canvas.setAttribute("data-log", "");

    // chart definition as text; the data as fallback content of the canvas
    canvas.chartSource = pre.textContent;
    canvas.textContent = pre.textContent.replace(/<!--[\s\S]*?-->/g, "");

    pre.replaceWith(container);
    container.appendChild(canvas);
  }
}

// Loads the CSV of a chart with data-chart-src; null on failure
async function loadChartSource(canvas) {
  const src = canvas.getAttribute("data-chart-src");
  try {
    const response = await fetch(src);
    if (!response.ok) throw new Error(`HTTP status ${response.status}`);
    return await response.text();
  } catch (error) {
    console.warn(`Failed to get chart data ${src}: ${error}`);
    return null;
  }
}

// Creates the charts of all canvas[data-chart] elements. The definition comes
// from canvas.chartSource (converted code blocks) or the canvas' HTML content
// (canvas elements in the deck's HTML).
async function initializeCharts() {
  convertCodeBlocks();

  const creations = [];
  for (const canvas of document.querySelectorAll("canvas[data-chart]")) {
    const source = (canvas.chartSource ?? canvas.innerHTML).trim();
    const comments = source.match(/<!--[\s\S]*?-->/g) || [];
    const CSV = source.replace(/<!--[\s\S]*?-->/g, "");

    if (!canvas.hasAttribute("data-chart-src")) {
      createChart(canvas, CSV, comments);
    } else {
      creations.push(
        loadChartSource(canvas).then((csv) => {
          if (csv !== null) createChart(canvas, csv, comments);
        })
      );
    }
  }
  await Promise.all(creations);
}

function allCharts() {
  return [...document.querySelectorAll("canvas[data-chart]")]
    .map((canvas) => canvas.chart)
    .filter(Boolean);
}

function recreateChart(canvas) {
  const config = canvas.chart.config;

  // inject correct pixel ratio, since global setting will not be used on *recreation*
  config.options.devicePixelRatio = pixelRatio;

  canvas.chart.destroy();
  canvas.chart = new Chart(canvas, config);
}

// When Reveal's scale is >1, i.e., when it is enlarging the slides
// increase the pixelRatio for canvas elements to get crisper results.
// Returns whether the ratio changed.
function adjustPixelRatio() {
  const previous = pixelRatio;
  if (printMode) pixelRatio = 2;
  else if (Reveal.getScale() > 1)
    pixelRatio = Math.max(window.devicePixelRatio, 2);
  else pixelRatio = window.devicePixelRatio;

  // set default pixel ratio. this one is used for *initially* creating
  // charts, *not* for recreateChart.
  Chart.defaults.devicePixelRatio = pixelRatio;
  return pixelRatio !== previous;
}

const Plugin = {
  id: "charts",
  init: async (deck) => {
    Reveal = deck;

    chartConfig = Reveal.getConfig().chart || {};
    if (chartConfig.defaults) mergeRecursive(Chart.defaults, chartConfig.defaults);

    if (printMode) Chart.defaults.animation = false;
    adjustPixelRatio();
    await initializeCharts();

    // The charts are created before the slides are laid out, i.e., with size
    // 0. Chart.js resizes them asynchronously, which for PDF export is too
    // late: resize them when the print layout is done (without animation
    // they are redrawn immediately).
    if (printMode) {
      const resizeAll = () => allCharts().forEach((chart) => chart.resize());
      Reveal.on("ready", resizeAll);
      Reveal.on("pdf-ready", resizeAll);
    }

    Reveal.on("ready", () => {
      // replay the animation when a chart's slide is shown
      Reveal.on("slidechanged", () => {
        const canvases =
          Reveal.getCurrentSlide().querySelectorAll("canvas[data-chart]");
        for (const canvas of canvases) {
          if (canvas.chart?.options.animation) recreateChart(canvas);
        }
      });

      // a new pixel ratio applies to the existing charts, too
      Reveal.on("resize", () => {
        if (adjustPixelRatio())
          document
            .querySelectorAll("canvas[data-chart]")
            .forEach((canvas) => canvas.chart && recreateChart(canvas));
      });
    });
  },
};

export default Plugin;
