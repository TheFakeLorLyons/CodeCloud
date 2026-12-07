// A Markdown preview script, as an extension such as a diagram renderer
// ships one: it shouts the text of shout code blocks, at first and after
// each update VS Code's preview announces.
function shout() {
  document.querySelectorAll('code.language-shout').forEach((block) => {
    block.textContent = block.textContent.toUpperCase();
  });
  document.body.dataset.providerPreview = 'ran';
  document.body.dataset.providerUpdates = String(Number(document.body.dataset.providerUpdates || 0) + 1);
}

window.addEventListener('vscode.markdown.updateContent', shout);
shout();
