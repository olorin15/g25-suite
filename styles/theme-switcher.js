// G25 Suite - Theme Switcher
// Allows users to switch between color themes on documentation pages

(function() {
  'use strict';

  const THEMES = ['kanagawa', 'nord', 'one', 'atom', 'material'];
  const STORAGE_KEY = 'g25-theme';

  function getStoredTheme() {
    try {
      return localStorage.getItem(STORAGE_KEY) || 'kanagawa';
    } catch (e) {
      return 'kanagawa';
    }
  }

  function setStoredTheme(theme) {
    try {
      localStorage.setItem(STORAGE_KEY, theme);
    } catch (e) {
      // Ignore storage errors
    }
  }

  function applyTheme(theme) {
    // Remove all theme classes
    THEMES.forEach(t => document.body.classList.remove(`theme-${t}`));
    // Add selected theme class
    document.body.classList.add(`theme-${theme}`);
    setStoredTheme(theme);
  }

  function createThemeSwitcher() {
    // Check if switcher already exists
    if (document.getElementById('g25-theme-switcher')) return;

    const currentTheme = getStoredTheme();

    const switcher = document.createElement('div');
    switcher.id = 'g25-theme-switcher';
    switcher.className = 'theme-switcher';
    switcher.innerHTML = `
      <label for="theme-select">Theme:</label>
      <select id="theme-select">
        <option value="kanagawa"${currentTheme === 'kanagawa' ? ' selected' : ''}>Kanagawa</option>
        <option value="nord"${currentTheme === 'nord' ? ' selected' : ''}>Nord</option>
        <option value="one"${currentTheme === 'one' ? ' selected' : ''}>One Dark</option>
        <option value="atom"${currentTheme === 'atom' ? ' selected' : ''}>Atom One</option>
        <option value="material"${currentTheme === 'material' ? ' selected' : ''}>Material</option>
      </select>
    `;

    document.body.appendChild(switcher);

    // Apply stored theme on load
    applyTheme(currentTheme);

    // Handle theme change
    document.getElementById('theme-select').addEventListener('change', function(e) {
      applyTheme(e.target.value);
    });
  }

  // Initialize when DOM is ready
  if (document.readyState === 'loading') {
    document.addEventListener('DOMContentLoaded', createThemeSwitcher);
  } else {
    createThemeSwitcher();
  }
})();
