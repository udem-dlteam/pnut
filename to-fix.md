# To fix

- [ ] **Runtime helper name collisions:** user functions `and()`, `defstr_arr()`, and `_pow2()` collide with awk runtime helpers `_and`, `_defstr_arr`, and `__pow2`, causing duplicate-function errors. Enforce function identifier restrictions and use a consistent runtime namespace.
- [ ] **Empty array initializers:** `int a[3] = {};` compiles but fails in the generated `pnut-sh` script with an unbound variable. Add zero-initialization or reject the form consistently.
- [ ] **Skipped tests counted as passed:** disabled tests in `run-tests.sh` return success and are included in `passed_tests`. Track skipped tests separately.
- [ ] **Uninitialized-variable warning:** `awk.c:142` declares `res` without initializing it. Initialize it or add a definite return after `fatal_error`.
- [ ] **Backend-specific diagnostic wording:** the changes in `47da2b6` name both backends even in backend-only builds. Prefer backend-neutral error messages.
- [ ] **BusyBox awk portability failures:** embedded-NUL strings and `%*` formats remain documented failures from `815401f`. Add regression coverage and address the remaining cases.
