assert_isequal(nelson.introspection.astversion(), '1.4.0');
assert_checkerror("nelson.introspection.astversion(1)", "Too many input arguments.");
assert_checkerror("[a,b] = nelson.introspection.astversion()", "Too many output arguments.");
