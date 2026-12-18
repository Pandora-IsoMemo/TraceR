(function() {
  var edgeHandlers = {};
  var nodeHandlers = {};
  var openHandlers = {};
  var zoomHandlers = {};

  function clearSelection(canvas) {
    canvas.querySelectorAll(".tracer-graph-selected").forEach(function(element) {
      element.classList.remove("tracer-graph-selected");
    });
  }

  document.addEventListener("click", function(event) {
    var button = event.target.closest(".tracer-graph-settings-toggle");
    if (!button) return;

    var layout = button.closest(".tracer-graph-layout");
    if (!layout) return;

    var open = layout.classList.toggle("settings-open");
    button.setAttribute("aria-expanded", open ? "true" : "false");
    button.classList.toggle("active", open);
  });

  (function registerColorInput() {
    var binding = new Shiny.InputBinding();
    $.extend(binding, {
      find: function(scope) {
        return $(scope).find("input.tracer-color-input");
      },
      getValue: function(element) {
        return element.value;
      },
      setValue: function(element, value) {
        element.value = value;
      },
      subscribe: function(element, callback) {
        $(element).on("input.traceRColor change.traceRColor", function() {
          callback(true);
        });
      },
      unsubscribe: function(element) {
        $(element).off(".traceRColor");
      },
      getRatePolicy: function() {
        return {policy: "debounce", delay: 250};
      },
      receiveMessage: function(element, data) {
        if (typeof data.value !== "string") return;
        this.setValue(element, data.value.toLowerCase());
        $(element).trigger("change");
      }
    });
    Shiny.inputBindings.register(binding, "traceR.colorInput");
  })();

  window.traceRInitializeEdgeClicks = function(outputId, inputId) {
    if (edgeHandlers[outputId]) return;
    edgeHandlers[outputId] = true;

    var down = null;
    function moved(event) {
      return !down || down.dragged ||
        Math.abs(event.clientX - down.x) > 4 ||
        Math.abs(event.clientY - down.y) > 4;
    }
    document.addEventListener("mousedown", function(event) {
      down = {x: event.clientX, y: event.clientY, dragged: false};
    }, true);
    document.addEventListener("mousemove", function(event) {
      if (down && moved(event)) down.dragged = true;
    }, true);

    document.addEventListener("click", function(event) {
      var container = document.getElementById(outputId);
      if (!container || !event.target.closest || moved(event)) return;

      var edge = event.target.closest(".edge");
      if (!edge || !container.contains(edge)) return;
      var title = edge.querySelector("title");
      if (!title) return;

      var canvas = edge.closest("[data-tracer-render]");
      if (canvas) {
        clearSelection(canvas);
        edge.classList.add("tracer-graph-selected");
      }
      Shiny.setInputValue(inputId, {
        title: title.textContent,
        render: canvas && canvas.getAttribute("data-tracer-render")
      }, {priority: "event"});
    });
  };

  window.traceRInitializeOpenCapsuleEvents = function(outputId, inputId) {
    if (openHandlers[outputId]) return;
    openHandlers[outputId] = true;

    document.addEventListener("click", function(event) {
      if (!event.target.closest) return;
      var button = event.target.closest("[data-tracer-open]");
      var container = document.getElementById(outputId);
      if (!button || !container || !container.contains(button)) return;

      Shiny.setInputValue(inputId, {
        id: button.dataset.tracerOpen,
        render: button.dataset.tracerOpenRender
      }, {priority: "event"});
    });
  };

  window.traceRInitializeNodeEvents = function(containerId, inputId) {
    if (nodeHandlers[inputId]) return;
    nodeHandlers[inputId] = true;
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
      try {
        capsules = JSON.parse(canvas.getAttribute("data-tracer-capsules") || "[]");
      } catch (error) {
        capsules = [];
      }
      var id = title.textContent;
      return {
        node: node,
        canvas: canvas,
        title: id,
        render: canvas.getAttribute("data-tracer-render"),
        capsule: capsules.indexOf(id) !== -1
      };
    }

    function moved(event) {
      return !down || down.dragged ||
        Math.abs(event.clientX - down.x) > 4 ||
        Math.abs(event.clientY - down.y) > 4;
    }

    document.addEventListener("mousedown", function(event) {
      down = {x: event.clientX, y: event.clientY, dragged: false};
    }, true);

    document.addEventListener("mousemove", function(event) {
      if (down && moved(event)) down.dragged = true;
    }, true);

    document.addEventListener("mouseover", function(event) {
      var context = nodeContext(event.target);
      if (context && context.capsule) {
        context.node.classList.add("tracer-graph-capsule");
      }
    }, true);

    ["click", "dblclick"].forEach(function(action) {
      document.addEventListener(action, function(event) {
        var context = nodeContext(event.target);
        if (!context) return;
        if (action === "dblclick" && context.capsule) event.stopPropagation();
        if (moved(event)) return;

        if (action === "click") {
          clearSelection(context.canvas);
          context.node.classList.add("tracer-graph-selected");
        }
        Shiny.setInputValue(inputId, {
          action: action,
          title: context.title,
          render: context.render
        }, {priority: "event"});
      }, true);
    });
  };

  window.traceRInitializeGraphZooming = function(outputId) {
    if (zoomHandlers[outputId]) return;
    zoomHandlers[outputId] = true;

    function initializePanzoom() {
      var container = document.getElementById(outputId);
      var element = container && container.querySelector("svg");
      if (!element || element.__panzoomInitialized) return;

      panzoom(element, {bounds: true, boundsPadding: 0.1});
      element.__panzoomInitialized = true;
    }

    function observeGraphContainer(target) {
      var observer = new MutationObserver(initializePanzoom);
      observer.observe(target, {childList: true, subtree: true});
      initializePanzoom();
    }

    var target = document.getElementById(outputId);
    if (target) {
      observeGraphContainer(target);
      return;
    }

    var bodyObserver = new MutationObserver(function() {
      var container = document.getElementById(outputId);
      if (!container) return;
      bodyObserver.disconnect();
      observeGraphContainer(container);
    });
    bodyObserver.observe(document.body, {childList: true, subtree: true});
  };
})();
