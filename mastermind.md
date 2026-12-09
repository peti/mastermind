% MASTERMIND(6) mastermind 1.0.0 | Games

# NAME

mastermind - guess a secret code of distinct pegs

# SYNOPSIS

**mastermind** [*OPTION*]... [*CODE*]

# DESCRIPTION

**mastermind** picks a secret code of distinct pegs and lets you guess it. The
pegs come from an alphabet of letters and digits, and no peg occurs twice in
a code. Every guess is scored with two numbers: how many of its pegs are in
the right position, and how many of its pegs occur in the code at all, in the
right position or not. A guess scored **2 / 5** has five pegs of the code, two
of them in the right place.

If *CODE* is given, it is the secret. Otherwise the secret is picked at
random. *CODE* must follow the rules of the game: one peg from the alphabet
for every position, and no peg twice.

Two inference engines follow the game and show what the scored guesses imply.
After every round they display a grid with the pegs that are still possible in
each position:

**Human Inference**
:   reasons the way a person would: it compares guesses that differ by one
    peg, counts colors, and deduces positions from the scores. Its
    conclusions are always correct, but it can miss some.

**Exhaustive Search**
:   keeps every code that matches all scored guesses. Its grid is exact.

The engine that plays is the one chosen with **\--inference** while guesses
are automatic, and Human Inference otherwise. The game ends as soon as that
engine's grid determines the code, even if the code has not been played yet.

When standard input and standard output are both terminals, and the terminal
can position the cursor, the game runs in a full-screen interface, described
under **KEY BINDINGS**. It shows the scored guesses, each followed by the
grid of the engine in view, and below them the draft of the next guess with a
preview of the grid that the draft would leave. When the game ends, the
interface closes and the scored guesses are printed.

Otherwise the game reads one guess per line from standard input, using the
first word of every line, and prints every scored guess with the grid of the
engine that plays. Once that engine knows all colors of the code, the game
also prints the guesses played so far with their scores. The game ends at the
end of input.

# OPTIONS

**\--alphabet**=*PEGS*
:   Play with the pegs in *PEGS*: distinct ASCII letters or digits. The
    default is **0123456789**.

**\--positions**=*N*
:   Use codes of *N* pegs. *N* must be positive and at most the number of
    pegs in the alphabet. The default is **5**.

**\--auto**[=*MODE*], **\--automatic**[=*MODE*]
:   Let the inference engine chosen with **\--inference** pick the guesses.
    A bare **\--auto** or **\--automatic** means **all**. *MODE* is one of:

    **none**
    :   Enter every guess yourself. This is the default.

    **colors**
    :   Guess automatically until the engine knows all colors of the code,
        then hand over to you.

    **all**
    :   Guess automatically until the code is solved, and print the scored
        guesses. This mode never opens the full-screen interface.

**\--manual**
:   Enter every guess yourself. This is the same as **\--auto**=**none**.

**\--inference**=**human**|**computer**
:   Choose the engine: **human** for Human Inference, **computer** for
    Exhaustive Search. The full-screen interface starts in that engine's
    view, and automatic guesses come from it. The default is **human**.

**\--hide**=**yes**|**no**
:   In the full-screen interface, mask the pegs of earlier guesses that the
    engine in view has ruled out, and show the pegs it knows to be in the code
    in bold. The printed history always shows complete guesses. The default
    is **yes**.

**\--hints**[=**yes**|**no**]
:   Show advisory hints in the full-screen interface, such as a warning when
    the draft contradicts the scored guesses. A bare **\--hints** means
    **yes**. The default is **no**.

**\--help**
:   Print a summary of the options and exit.

A required value can follow its option after **=** or as the next argument.
An optional value, as for **\--auto** and **\--hints**, must follow after
**=**: in **\--auto all**, the word **all** is taken as *CODE*.

# KEY BINDINGS

These keys work in the full-screen interface. The draft starts with the
positions that the human engine has already settled filled in, and with the
cursor on the first empty position. Empty positions show as **\_**.

## Editing the draft

*peg*
:   Put the peg into the position under the cursor and move to the next
    position. Only pegs from the alphabet are accepted.

**Backspace**
:   Clear the position under the cursor. If it is already empty, clear the
    previous position and move there.

**Delete**, **Space**
:   Clear the position under the cursor. If it is already empty, clear the
    next position and move there.

**Ctrl-U**
:   Reset the draft to the positions that the human engine has settled.

**Tab**
:   Fill the empty positions that have only one possible peg in the grid
    next to the draft. Pressed again right away, fill all positions with
    different pegs that the grid allows, picked at random. If no such code
    exists, **Tab** does nothing. In Exhaustive Search, **Tab** only fills
    in codes that match every scored guess. In Human Inference, it follows
    the grid on display, which can contradict an earlier guess, but it
    never fills in a guess that was already played: if every code that
    fits is one, **Tab** does nothing.

**Ctrl-G**
:   Replace the draft with the suggestion of the engine in view. Exhaustive Search
    suggests a random code that matches every scored guess. Human Inference
    suggests the next step of its strategy: a guess that tests colors while
    the colors are unknown, an untried arrangement of the grid afterwards.
    It never suggests a guess that was already played.

**Enter**
:   Submit the draft. Every position must hold a peg, and no peg may occur
    twice.

## Moving the cursor

**Left**, **Right**
:   Move to the previous or next position.

**Home**, **Ctrl-A**
:   Move to the first position.

**End**, **Ctrl-E**
:   Move to the last position.

## Changing the view

**Ctrl-T**
:   Switch between Human Inference and Exhaustive Search. Both see the same
    scored guesses.

**Ctrl-V**
:   Switch the grids between the possible pegs of every position and the
    union of all possible pegs.

**Ctrl-O**
:   Switch between masking and showing ruled-out pegs in earlier guesses.
    Confirmed pegs are bold only while masking is on. See **\--hide**.

**Page Up**, **Page Down**
:   Scroll the history of scored guesses back or forward when it does not
    fit the screen.

## Leaving the game

**Esc**
:   End the game and print the scored guesses.

**Ctrl-C**
:   Abort the game without printing anything.

# EXAMPLES

Play the default game: five positions, pegs **0** to **9**, a random secret.

    mastermind

Play with four positions out of six letters, and set the secret:

    mastermind --alphabet=ABCDEF --positions=4 ABDF

Watch the exhaustive engine solve a game:

    mastermind --auto --inference=computer

Let the human engine find the colors, then place the pegs yourself:

    mastermind --auto=colors

# EXIT STATUS

**0**
:   The game ended, or **\--help** printed the usage.

**1**
:   An option, the number of positions, the alphabet, or *CODE* was
    invalid. The message and a usage summary go to standard error.

**Ctrl-C** ends the process with the signal **SIGINT**, which shells report
as status **130**.

# ENVIRONMENT

**TERM**
:   Names the terminal type. The full-screen interface needs a terminal that
    can move the cursor, clear the screen and lines, and reset attributes.
    Without one, the game reads guesses line by line.

# NOTES

Exhaustive Search keeps every possible code in memory, one byte per position.
With *n* pegs and *k* positions, that is *n*! / (*n* - *k*)! codes: about 121 MB
for 14 pegs and 7 positions, 4.2 GB for 16 pegs and 8 positions. Human
Inference needs no such memory, so it can play much larger games as long as
Exhaustive Search is never selected.

# AUTHOR

Peter Simons \<simons@cryp.to\>

# COPYRIGHT

Copyright (c) 2026, Peter Simons. **mastermind** is free software, distributed
under the BSD 3-Clause License; see the file **LICENSE** in the source
distribution.

# SEE ALSO

Mastermind (board game)
:   <https://en.wikipedia.org/wiki/Mastermind_(board_game)>

Bulls and Cows
:   <https://en.wikipedia.org/wiki/Bulls_and_cows>
