#include <curses.h>
#include <stdio.h>
#include <string.h>

void *mastermind_start(void)
{
    SCREEN *screen = newterm(NULL, stdout, stdin);
    if (screen == NULL)
        return NULL;

    if (cbreak() == ERR || noecho() == ERR || keypad(stdscr, TRUE) == ERR) {
        endwin();
        delscreen(screen);
        return NULL;
    }

    /* Accept Shift-Backspace in both CSI-u and xterm modifyOtherKeys form. */
    define_key("\033[8;2u", KEY_SDC);
    define_key("\033[127;2u", KEY_SDC);
    define_key("\033[27;2;8~", KEY_SDC);
    define_key("\033[27;2;127~", KEY_SDC);

    return screen;
}

void mastermind_stop(void *screen)
{
    if (screen != NULL) {
        endwin();
        delscreen(screen);
    }
}

int mastermind_height(void)
{
    return getmaxy(stdscr);
}

void mastermind_draw(const char *frame, int cursor_row, int cursor_column)
{
    int height, width;
    getmaxyx(stdscr, height, width);
    erase();

    for (int row = 0; row < height && *frame != '\0'; ++row) {
        int length = (int)strcspn(frame, "\n");
        mvaddnstr(row, 0, frame, length < width ? length : width);
        frame += length;
        if (*frame == '\n')
            ++frame;
    }

    if (cursor_row < height && cursor_column < width)
        move(cursor_row, cursor_column);
    refresh();
}

int mastermind_key(void)
{
    int key = getch();
    switch (key) {
    case KEY_LEFT:      return 2;
    case KEY_RIGHT:     return 6;
    case KEY_SDC:       return -2;
    case KEY_PPAGE:     return 16;
    case KEY_NPAGE:     return 14;
    case KEY_DC:
    case KEY_BACKSPACE:
    case 127:           return '\b';
    case KEY_ENTER:
    case '\r':          return '\n';
    default:            return key;
    }
}
