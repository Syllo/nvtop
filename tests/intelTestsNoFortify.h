// Force-included in every intelTests source, after the command-line macros.
// A fortified readlink is an inline wrapper that calls the real readlink (or
// __readlink_chk) and bypasses the intel_test_readlink mock. Undefining
// _FORTIFY_SOURCE with -U is not enough when the build flags pass
// -Wp,-D_FORTIFY_SOURCE=N, because those reach the preprocessor after -U.
#undef _FORTIFY_SOURCE
