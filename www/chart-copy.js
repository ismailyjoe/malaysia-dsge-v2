// Copy the full-resolution PNG produced by the same chart's download handler.
window.copyDSGEChart = function (button) {
  const panel = button.closest('.chart-card');
  const status = panel.querySelector('.chart-copy-status');
  const link = panel.querySelector('a.shiny-download-link');
  const say = text => { status.textContent = text; };
  if (!link || !link.href || link.classList.contains('disabled')) {
    say('Run the chart first, then try again.'); return;
  }
  if (!navigator.clipboard || !navigator.clipboard.write || !window.ClipboardItem) {
    say('Use Download PNG, or open the app in your browser to copy images.'); return;
  }
  button.disabled = true;
  say('Preparing image…');
  const png = fetch(link.href, {credentials: 'same-origin'})
    .then(response => {
      if (!response.ok || !(response.headers.get('content-type') || '').includes('image/png')) {
        throw new Error('Chart PNG is unavailable');
      }
      return response.blob();
    });
  png.catch(() => {}); // Keep a rejected fetch handled even if clipboard permission fails first.
  // Invoke write during the click; the promised PNG retains user-gesture support.
  try {
    navigator.clipboard.write([new ClipboardItem({'image/png': png})])
      .then(() => say('Copied — paste into PowerPoint or Word.'))
      .catch(() => say('Copy was blocked or the chart is unavailable. Use Download PNG.'))
      .finally(() => { button.disabled = false; });
  } catch (error) {
    png.catch(() => {});
    button.disabled = false;
    say('Copy is unavailable in this browser. Use Download PNG.');
  }
};
