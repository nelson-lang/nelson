%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
function test_suites = run_impl_directories(...
    directories_list, option, nbWorkers, runtimeOptions, stoponfail, nelson_version_str)
  if isempty(directories_list)
    error('Nelson:tests_manager:noValidDirectory', 'No valid directory.');
  end
  test_suites = create_test_suites();
  nbTestSuites = length(directories_list);
  fprintf(stdout, [newline, _('Tests running on %d workers.'), newline], nbWorkers);
  for k = 1:nbTestSuites
    if test_suites.errors ~= 0 && stoponfail
      return
    end
    tests_dir = directories_list{k};
    suiteName = directory_suite_name(tests_dir);
    classname = [nelson_version_str, '.', suiteName];
    run_impl_print_module_header(k, nbTestSuites, tests_dir);
    test_suite = process_test_cases_directory(...
      tests_dir, option, classname, tests_dir, nbWorkers, runtimeOptions, stoponfail);
    test_suites = run_impl_append_suites(test_suites, test_suite);
  end
end
%=============================================================================
function name = directory_suite_name(tests_dir)
  trimmed = tests_dir;
  while ~isempty(trimmed) && (trimmed(end) == '/' || trimmed(end) == '\')
    trimmed(end) = [];
  end
  separators = find(trimmed == '/' | trimmed == '\');
  if isempty(separators)
    name = trimmed;
  else
    name = trimmed(separators(end) + 1:end);
  end
  if isempty(name)
    name = 'directory';
  end
end
%=============================================================================
