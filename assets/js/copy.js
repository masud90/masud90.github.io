// Adds a Copy button to install commands and to code blocks on project pages.
(function () {
  var blocks = document.querySelectorAll('pre.install, .prose pre');
  if (!blocks.length) return;

  var status = document.createElement('div');
  status.className = 'sr-only';
  status.setAttribute('aria-live', 'polite');
  document.body.appendChild(status);

  blocks.forEach(function (pre) {
    var box = document.createElement('div');
    box.className = 'code-box';
    pre.parentNode.insertBefore(box, pre);
    box.appendChild(pre);

    var button = document.createElement('button');
    button.type = 'button';
    button.className = 'copy';
    button.textContent = 'Copy';
    box.appendChild(button);

    var timer;
    function show(label, message) {
      button.textContent = label;
      status.textContent = message;
      clearTimeout(timer);
      timer = setTimeout(function () {
        button.textContent = 'Copy';
        status.textContent = '';
      }, 2000);
    }
    // If the browser blocks copying, select the text so it can be copied by hand.
    function selectText() {
      var range = document.createRange();
      range.selectNodeContents(pre);
      var selection = window.getSelection();
      selection.removeAllRanges();
      selection.addRange(range);
      show('Selected', 'Code selected. Copy it with your keyboard.');
    }

    button.addEventListener('click', function () {
      if (!navigator.clipboard) return selectText();
      navigator.clipboard.writeText(pre.textContent.replace(/\s+$/, '')).then(function () {
        show('Copied', 'Copied to clipboard');
      }, selectText);
    });
  });
})();
