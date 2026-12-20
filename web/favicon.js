(function (root) {
  function createFaviconUpdater(options) {
    var document = options.document;
    var link = options.link;
    var baseHref = options.baseHref;
    var baseImage = options.baseImage || new options.Image();
    var currentCount = null;
    var pendingCount = null;

    function draw(count) {
      if (count <= 0) {
        pendingCount = null;
        if (link) link.href = baseHref;
        return;
      }
      if (!baseImage.complete) {
        pendingCount = count;
        return;
      }
      pendingCount = null;
      var canvas = document.createElement("canvas");
      canvas.width = 64;
      canvas.height = 64;
      var context = canvas.getContext("2d");
      if (!context || !link) return;
      if (baseImage.naturalWidth > 0) {
        context.drawImage(baseImage, 0, 0, 64, 64);
      }
      var label = count > 99 ? "99+" : String(count);
      var fontSize = label.length >= 3 ? 16 : label.length === 2 ? 24 : 28;
      var radius = label.length >= 3 ? 17 : 19;
      var center = 43;
      context.beginPath();
      context.arc(center, center, radius, 0, Math.PI * 2);
      context.fillStyle = "#d92d20";
      context.fill();
      context.lineWidth = 3;
      context.strokeStyle = "#ffffff";
      context.stroke();
      context.fillStyle = "#ffffff";
      context.font = "700 " + fontSize + "px -apple-system, BlinkMacSystemFont, 'Segoe UI', sans-serif";
      context.textAlign = "center";
      context.textBaseline = "middle";
      context.fillText(label, center, center + 1);
      link.href = canvas.toDataURL("image/png");
    }

    function update(count) {
      if (count === currentCount) return;
      currentCount = count;
      draw(count);
    }

    function flushPending() {
      if (pendingCount !== null) {
        var count = pendingCount;
        pendingCount = null;
        draw(count);
      }
    }

    baseImage.addEventListener("load", flushPending);
    baseImage.addEventListener("error", flushPending);
    baseImage.src = baseHref;

    return { update: update, draw: draw };
  }

  var api = { createFaviconUpdater: createFaviconUpdater };
  if (typeof module !== "undefined" && module.exports) module.exports = api;
  root.HomeAgentsFavicon = api;
})(typeof globalThis !== "undefined" ? globalThis : this);
