// The viewer runs inside a frame of its own, which is the same page the
// standalone build produces, so one renderer serves the file, the widget and
// the application. The host talks to it with messages.
window.VolumrFrame = (function () {
  var seq = 0;
  function create(el, opts) {
    var frame = document.createElement('iframe');
    frame.setAttribute('title', 'Volume viewer');
    frame.style.cssText = 'width:100%;height:100%;border:0;display:block';
    frame.srcdoc = opts.html;
    el.innerHTML = '';
    el.appendChild(frame);

    var pending = {};
    // The frame loads its payload before it can be told anything, so messages
    // sent in the meantime are held and delivered when it says it is ready.
    var ready = false, queue = [];
    function onMessage(ev) {
      if (ev.source !== frame.contentWindow) return;
      var d = ev.data;
      if (!d || d.volumr === undefined) return;
      if (d.volumr === 'ready') {
        ready = true;
        while (queue.length) frame.contentWindow.postMessage(queue.shift(), '*');
      }
      if (d.volumr === 'snapshot' && pending[d.payload.id]) {
        pending[d.payload.id](d.payload.dataUrl);
        delete pending[d.payload.id];
        return;
      }
      if (typeof opts.on === 'function') opts.on(d.volumr, d.payload);
    }
    window.addEventListener('message', onMessage);

    function post(msg) {
      if (!ready) { queue.push(msg); return; }
      if (frame.contentWindow) frame.contentWindow.postMessage(msg, '*');
    }
    return {
      set: function (options) { post({ volumr: 'set', options: options }); },
      camera: function () { post({ volumr: 'camera' }); },
      snapshot: function (done) {
        var id = 'snap' + (++seq);
        pending[id] = done;
        post({ volumr: 'snapshot', id: id });
      },
      destroy: function () { window.removeEventListener('message', onMessage); }
    };
  }
  return { create: create };
})();
