// The Recipes gallery (articles/recipes/index.html): the search box and the category chips filter the cards. Every
// other page has no #recipe-search, and this does nothing there.
document.addEventListener('DOMContentLoaded', () => {
  const search = document.getElementById('recipe-search');
  if (!search) return;
  const cards = Array.from(document.querySelectorAll('.recipe-card'));
  const chips = Array.from(document.querySelectorAll('.recipe-chip'));
  const count = document.querySelector('.recipe-count');
  const none = document.querySelector('.recipe-none');
  // The pressed chip says where to start; a reload or Back can also bring back the search box's words
  let category = chips.find((chip) => chip.getAttribute('aria-pressed') === 'true')?.dataset.category ?? '';

  const filter = () => {
    const words = search.value.toLowerCase().split(/\s+/).filter(Boolean);
    let shown = 0;
    for (const card of cards) {
      const text = card.dataset.search;
      const match =
        (category === '' || card.dataset.category === category) && words.every((word) => text.includes(word));
      card.hidden = !match;
      if (match) shown += 1;
    }
    count.textContent = `${shown} ${shown === 1 ? 'recipe' : 'recipes'}`;
    none.hidden = shown > 0;
  };

  search.addEventListener('input', filter);
  for (const chip of chips) {
    chip.addEventListener('click', () => {
      category = chip.dataset.category;
      for (const other of chips) other.setAttribute('aria-pressed', String(other === chip));
      filter();
    });
  }
  filter();
});
