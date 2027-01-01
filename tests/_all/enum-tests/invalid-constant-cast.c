// expect_comp_failure
// A cast's abstract declarator is not a constant expression operand.
#define noreturn
enum { BAD = (int *)0 };
