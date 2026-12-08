// SPDX-License-Identifier: AGPL-3.0-or-later
// A button that asks twice, for what cannot be brought back (deleting a set): the first press arms it, its second label
// in the danger colour (style.css .armed), and the second press does it. It stays armed until pressed again.
export function askTwice(button, { label, armedLabel, act }) {
  button.addEventListener("click", () => {
    if (!button.classList.contains("armed")) {
      button.classList.add("armed");
      button.textContent = armedLabel;
      return;
    }
    button.classList.remove("armed");
    button.textContent = label;
    act();
  });
}
