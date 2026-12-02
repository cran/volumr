HTMLWidgets.widget({

  name: 'volumr',
  type: 'output',

  factory: function (el, width, height) {
    var view = null;
    var lastNonce = null;
    var lastHtml = null;

    function notify(inputId, suffix, value) {
      if (window.Shiny && inputId)
        Shiny.setInputValue(inputId + suffix, value, { priority: 'event' });
    }

    return {
      renderValue: function (x) {
        // A new page means a new payload, so the frame is rebuilt; the same
        // page with new options is only told the options.
        if (view === null || x.html !== lastHtml) {
          if (view !== null) view.destroy();
          lastHtml = x.html;
          view = window.VolumrFrame.create(el, {
            html: x.html,
            on: function (type, payload) { notify(x.inputId, '_' + type, payload); }
          });
          if (x.options) view.set(x.options);
        } else if (x.options) {
          view.set(x.options);
        }
        // The camera belongs to the pointer, so a value from the server is
        // applied only when it carries a nonce that has not been seen before.
        if (x.camera && x.cameraNonce !== lastNonce) {
          lastNonce = x.cameraNonce;
          view.set(x.camera);
        }
      },
      resize: function (w, h) {},
      getView: function () { return view; }
    };
  }
});

if (window.Shiny) {
  Shiny.addCustomMessageHandler('volumr:set', function (msg) {
    var w = HTMLWidgets.find('#' + msg.id);
    if (w && w.getView && w.getView()) w.getView().set(msg.options);
  });

  Shiny.addCustomMessageHandler('volumr:download', function (msg) {
    var w = HTMLWidgets.find('#' + msg.id);
    if (!w || !w.getView || !w.getView()) return;
    w.getView().snapshot(function (dataUrl) {
      var a = document.createElement('a');
      a.href = dataUrl;
      a.download = msg.filename || 'volume.png';
      document.body.appendChild(a);
      a.click();
      document.body.removeChild(a);
    });
  });
}
