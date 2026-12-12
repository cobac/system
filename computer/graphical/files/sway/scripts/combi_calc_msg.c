#include <ctype.h>
#include <rofi/mode-private.h>
#include <rofi/mode.h>
#include <stdlib.h>

extern Mode combi_mode;
extern Mode *rofi_collect_modes_search(const char *name);
extern void *rofi_view_get_active(void);
extern const char *rofi_view_get_user_input(const void *state);

static Mode *calc_mode = NULL;

static int has_digit(const char *s) {
    if (!s) return 0;
    for (; *s; s++) {
        if (isdigit((unsigned char)*s)) return 1;
    }
    return 0;
}

static char *combi_calc_get_message(const Mode *sw) {
    (void)sw;
    void *state = rofi_view_get_active();
    const char *input = state ? rofi_view_get_user_input(state) : NULL;
    if (!has_digit(input)) {
        return NULL;
    }
    if (!calc_mode) {
        calc_mode = rofi_collect_modes_search("calc");
    }
    if (calc_mode && calc_mode->_get_message) {
        return calc_mode->_get_message(calc_mode);
    }
    return NULL;
}

__attribute__((constructor))
static void init_combi_calc_msg(void) {
    unsetenv("LD_PRELOAD");
    combi_mode._get_message = combi_calc_get_message;
}
