/**
 * Wordle Solver Frontend Controller
 * Handles grid navigation, color cycling, and UI feedback.
 */

const TILE_COLORS = ["empty", "gray", "yellow", "green"];
const MESSAGE_DISPLAY_TIME = 2000;
const MESSAGE_FADE_DURATION = 500;

document.addEventListener("DOMContentLoaded", initializeApp);
document.body.addEventListener("htmx:afterSwap", initializeApp);

/**
 * Sets up the application state after a page load or HTMX swap.
 */
function initializeApp() {
  focusFirstInput();
  handleMessageUI();
}

/**
 * Global click listener using event delegation for suggestions.
 */
document.body.addEventListener("click", (e) => {
  if (e.target.classList.contains("suggestion-item")) {
    fillWord(e.target.dataset.word);
  }
});

/**
 * Keyboard listener for grid navigation and shortcuts.
 */
document.addEventListener("keydown", (e) => {
  if (!e.target.classList.contains("cell-input")) return;

  const input = e.target;
  const row = input.closest(".grid-row");
  const inputs = Array.from(row.querySelectorAll(".cell-input"));
  const colIdx = inputs.indexOf(input);

  const handlers = {
    Enter: () => submitGuess(input),
    Home: () => inputs[0].focus(),
    End: () => inputs[4].focus(),
    ArrowRight: () => moveFocus(inputs, colIdx, 1),
    ArrowLeft: () => moveFocus(inputs, colIdx, -1),
    ArrowUp: () => cycleColor(input, true),
    ArrowDown: () => cycleColor(input, false),
    Delete: () => clearCurrentCell(input),
    Backspace: () => handleBackspace(inputs, colIdx),
  };

  if (handlers[e.key]) {
    e.preventDefault();
    handlers[e.key]();
  } else if (isLetterKey(e)) {
    autoAdvance(inputs, colIdx);
  }
});

/**
 * Handles the lifecycle of error/success messages (shaking and auto-fading).
 */
function handleMessageUI() {
  const msg = document.querySelector(".message");
  if (!msg) return;

  const activeRow = document.querySelector(".active-row");

  // Trigger shake if it's an error
  if (msg.classList.contains("error-message") && activeRow) {
    triggerShake(activeRow);
  }

  // Auto-remove message after timeout
  setTimeout(() => {
    msg.classList.add("fade-out");
    setTimeout(() => msg.remove(), MESSAGE_FADE_DURATION);
  }, MESSAGE_DISPLAY_TIME);
}

/**
 * Submits the current form guess.
 * @param {HTMLElement} input - The currently focused input element.
 */
function submitGuess(input) {
  const form = input.closest("form");
  if (form) {
    form.querySelector(".hidden-submit").click();
  }
}

/**
 * Moves focus relative to the current cell.
 * @param {HTMLElement[]} inputs - Array of inputs in the row.
 * @param {number} currentIdx - Current column index.
 * @param {number} offset - Direction to move (1 or -1).
 */
function moveFocus(inputs, currentIdx, offset) {
  const nextIdx = currentIdx + offset;
  if (nextIdx >= 0 && nextIdx < inputs.length) {
    inputs[nextIdx].focus();
  }
}

/**
 * Cycles the color state of a cell.
 * @param {HTMLElement} inputElement - The text input within the cell.
 * @param {boolean} forward - Direction of cycle.
 */
function cycleColor(inputElement, forward) {
  const cellDiv = inputElement.closest(".cell");
  const hiddenInput = cellDiv?.querySelector('input[type="hidden"]');
  if (!cellDiv || !hiddenInput) return;

  let idx = TILE_COLORS.indexOf(hiddenInput.value || "empty");
  idx = forward
    ? (idx + 1) % TILE_COLORS.length
    : (idx - 1 + TILE_COLORS.length) % TILE_COLORS.length;

  const newColor = TILE_COLORS[idx];
  hiddenInput.value = newColor;

  cellDiv.classList.remove(...TILE_COLORS);
  cellDiv.classList.add(newColor);
}

/**
 * Handles backspace logic (clearing previous cell if current is empty).
 */
function handleBackspace(inputs, colIdx) {
  if (inputs[colIdx].value === "" && colIdx > 0) {
    const prev = inputs[colIdx - 1];
    prev.focus();
    prev.value = "";
  } else {
    inputs[colIdx].value = "";
  }
}

/**
 * Fills the active row with a word from the suggestions sidebar.
 * @param {string} word - The 5-letter word to fill.
 */
function fillWord(word) {
  const activeRow = document.querySelector(".active-row");
  if (!activeRow) return;

  const inputs = activeRow.querySelectorAll(".cell-input");
  const hiddenInputs = activeRow.querySelectorAll('input[type="hidden"]');
  const cells = activeRow.querySelectorAll(".cell");

  word.split("").forEach((char, i) => {
    inputs[i].value = char.toUpperCase();
    hiddenInputs[i].value = "empty";
    cells[i].classList.remove(...TILE_COLORS);
    cells[i].classList.add("empty");
  });

  inputs[0].focus();
}

function focusFirstInput() {
  document.querySelector(".active-row .cell-input")?.focus();
}

function clearCurrentCell(input) {
  input.value = "";
}

function triggerShake(element) {
  element.classList.add("shake");
  setTimeout(() => element.classList.remove("shake"), 500);
}

function isLetterKey(event) {
  return (
    /^[a-zA-Z]$/.test(event.key) &&
    !event.ctrlKey &&
    !event.altKey &&
    !event.metaKey
  );
}

/**
 * Advances focus to the next cell after a brief delay to allow value entry.
 */
function autoAdvance(inputs, colIdx) {
  if (colIdx < 4) {
    setTimeout(() => inputs[colIdx + 1].focus(), 10);
  }
}
