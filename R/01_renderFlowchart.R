#' Render flowchart
#'
#' @param graph reactive graph object
#' @return rendered flowchart
#' @export
renderFlowchart <- function(graph) {
  req(graph())
  tryCatch(
    {
      render_graph(graph(), as_svg = TRUE)
    },
    error = function(e) {
      message <- paste("An error occurred while creating the graph:", e$message, sep = "\n")
      shinyalert(
        title = "Error",
        text = message,
        type = "error"
      )
      return(NULL)
    }
  )
}

#' Report edge clicks to Shiny
#'
#' DiagrammeR only reports node clicks, so edge clicks are forwarded from the
#' rendered SVG as `inputId`, holding the Graphviz edge title (for example
#' `1->2`). Inside the Network module, the payload also contains the `render`
#' token of the graph that was clicked.
#'
#' @param outputId Graph container ID, including any Shiny module namespace
#' @param inputId Namespaced Shiny input ID that receives the click
#' @export
initialize_edge_clicks <- function(outputId, inputId) {
  selector <- jsonlite::toJSON(paste0("#", outputId, " .edge"), auto_unbox = TRUE)
  input_id <- jsonlite::toJSON(inputId, auto_unbox = TRUE)
  shinyjs::runjs(paste0('
  $(document).off("click.tracerEdge", ', selector, ').on("click.tracerEdge", ', selector, ', function() {
    var canvas = this.closest("[data-tracer-render]");
    if (canvas) {
      canvas.querySelectorAll(".tracer-graph-selected").forEach(function(element) {
        element.classList.remove("tracer-graph-selected");
      });
      this.classList.add("tracer-graph-selected");
    }
    Shiny.setInputValue(', input_id, ', {
      title: $(this).children("title").text(),
      render: $(this).closest("[data-tracer-render]").attr("data-tracer-render")
    }, {priority: "event"});
  });'))
}

# Forwards node clicks and double-clicks inside `outputId` to `inputId` as
# `{action, title, render}`. Listeners use the capture phase because panzoom
# stops double-click propagation on the graph container. Pointer movements
# beyond a small threshold (panning) are not reported. Capsule nodes listed in
# the container's `data-tracer-capsules` get the `tracer-graph-capsule` class,
# clicks highlight the selected graph element, and double-clicks on capsules
# are not passed on to panzoom.
.tracer_initialize_node_events <- function(outputId, inputId) {
  container_id <- jsonlite::toJSON(outputId, auto_unbox = TRUE)
  input_id <- jsonlite::toJSON(inputId, auto_unbox = TRUE)
  shinyjs::runjs(paste0('
(function() {
  var containerId = ', container_id, ';
  var inputId = ', input_id, ';
  window.traceRNodeEvents = window.traceRNodeEvents || {};
  if (window.traceRNodeEvents[inputId]) return;
  window.traceRNodeEvents[inputId] = true;
  var down = null;

  function nodeContext(target) {
    var container = document.getElementById(containerId);
    if (!container || !target || !target.closest) return null;
    var node = target.closest(".node");
    if (!node || !container.contains(node)) return null;
    var canvas = node.closest("[data-tracer-render]");
    var title = node.querySelector("title");
    if (!canvas || !title) return null;
    var capsules = [];
    try { capsules = JSON.parse(canvas.getAttribute("data-tracer-capsules") || "[]"); } catch (e) {}
    var id = title.textContent;
    return {
      node: node, canvas: canvas, title: id,
      render: canvas.getAttribute("data-tracer-render"),
      capsule: capsules.indexOf(id) !== -1
    };
  }

  function moved(event) {
    return !down || down.dragged || Math.abs(event.clientX - down.x) > 4 || Math.abs(event.clientY - down.y) > 4;
  }

  document.addEventListener("mousedown", function(event) {
    down = {x: event.clientX, y: event.clientY, dragged: false};
  }, true);

  document.addEventListener("mousemove", function(event) {
    if (down && moved(event)) down.dragged = true;
  }, true);

  document.addEventListener("mouseover", function(event) {
    var context = nodeContext(event.target);
    if (context && context.capsule) context.node.classList.add("tracer-graph-capsule");
  }, true);

  ["click", "dblclick"].forEach(function(action) {
    document.addEventListener(action, function(event) {
      var context = nodeContext(event.target);
      if (!context) return;
      if (action === "dblclick" && context.capsule) event.stopPropagation();
      if (moved(event)) return;
      if (action === "click") {
        context.canvas.querySelectorAll(".tracer-graph-selected").forEach(function(element) {
          element.classList.remove("tracer-graph-selected");
        });
        context.node.classList.add("tracer-graph-selected");
      }
      Shiny.setInputValue(inputId, {
        action: action, title: context.title, render: context.render
      }, {priority: "event"});
    }, true);
  });
})();'))
}

#' Initialize panzoom
#'
#' @param outputId Graph output ID, including any Shiny module namespace
#' @export
initialize_graph_zooming <- function(outputId = "flowchart") {
  selector <- jsonlite::toJSON(paste0("#", outputId), auto_unbox = TRUE)
  shinyjs::runjs(paste0('
  var graphSelector = ', selector, ';
  function initializePanzoom() {
  var element = document.querySelector(graphSelector + " svg");

  if (element && element.tagName.toLowerCase() === "svg") {
    // Check if panzoom is already initialized
    if (!element.__panzoomInitialized) {
      panzoom(element, {
        bounds: true,
        boundsPadding: 0.1
      });
      element.__panzoomInitialized = true; // Mark this SVG as initialized
    }
  }
}

function observeGraphContainer(targetNode) {
  var observer = new MutationObserver(function (mutationsList) {
    for (var mutation of mutationsList) {
      if (mutation.type === "childList") {
        initializePanzoom();
      }
    }
  });

  observer.observe(targetNode, {
    childList: true,
    subtree: true
  });
}

function setupGraphObserver() {
  var targetNode = document.querySelector(graphSelector);
  if (targetNode) {
    observeGraphContainer(targetNode);
    initializePanzoom();
    return;
  }

  var bodyObserver = new MutationObserver(function () {
    var targetNode = document.querySelector(graphSelector);
    if (!targetNode) return;
    bodyObserver.disconnect();
    observeGraphContainer(targetNode);
    initializePanzoom();
  });
  bodyObserver.observe(document.body, {
    childList: true,
    subtree: true
  });
}

setupGraphObserver();
'))
}
