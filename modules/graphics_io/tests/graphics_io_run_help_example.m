function graphics_io_run_help_example(code, filename, index)
  %=============================================================================
  % Copyright (c) 2016-present Allan CORNET (Nelson)
  %=============================================================================
  % This file is part of Nelson.
  %=============================================================================
  % LICENCE_BLOCK_BEGIN
  % SPDX-License-Identifier: LGPL-3.0-or-later
  % LICENCE_BLOCK_END
  %=============================================================================
  % the en and fr pages run in parallel and write the same file names: each example
  % gets its own folder, a tempdir variable hides the function while it runs
  exampleFolder = tempname();
  mkdir(exampleFolder);
  folderCleanup = onCleanup(@() rmdir(exampleFolder, 's'));
  tempdir = [exampleFolder, filesep]; %#ok<NLS0004>
  try
    evalc(code);
  catch exception
    if strcmp(exception.identifier, 'Nelson:graphics:figureSessionDisconnected')
      % a disconnected Windows session cannot draw: the test is skipped
      rethrow(exception);
    end
    error(_('Help example failed in "%s" at example %d: %s'), ...
          filename, index, exception.message);
  end
  %=============================================================================
