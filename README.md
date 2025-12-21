# Wordle Solver
A web-based Wordle helper built with Common Lisp.

## Running

1. Clone the repository

``` sh
git clone https://github.com/c-a-ray/wordle-solver.git
cd wordle-solver
```

2. Run

``` sh
# Using default port (8080)
docker-compose up

# Using a custom port
PORT=9000 docker-compose up
```

## Usage

1. Enter your Wordle guess in the current row
2. Use the left/right arrow keys to navigate between cells (home/end keys also work)
3. Use backspace/delete keys to delete letters
4. Use the up/down arrow keys to cycle through colors (green, yellow, gray, empty)
5. Press Enter to submit your guess
6. Review the suggestions in the sidebar
7. Click on a suggestion to fill the current row with that word
8. Use the Reset button to start a new game

## Data Sources

- The full word list was taken from [tabatkins/wordle-list](https://github.com/tabatkins/wordle-list), which is licensed under an [MIT License](https://github.com/tabatkins/wordle-list/blob/main/LICENSE).
- Word frequency data is derived from [Peter Norvig's compilation](https://norvig.com/google-books-common-words.txt), based on the [Google Books Ngram data](https://books.google.com/ngrams/info), which is licensed under [CC BY 3.0](https://creativecommons.org/licenses/by/3.0/).
