/*
 * z3 5 removed Z3_mk_set_has_size from its C API, but the pinned haskell-z3
 * commit still imports it. Nothing in this project calls it, so link a stub.
 */
void Z3_mk_set_has_size(void);

void Z3_mk_set_has_size(void)
{
    __builtin_trap();
}
