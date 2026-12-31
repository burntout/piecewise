/* One pointer that lives as long as the process. GHCi may reset Haskell
 * globals on :reload, but it leaves C ones alone. See Piecewise.Live. */
static void *stored = 0;

void *piecewise_load(void) { return stored; }
void piecewise_save(void *p) { stored = p; }
