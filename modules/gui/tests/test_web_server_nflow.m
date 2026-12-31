%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--WEIGHT 8-->
%=============================================================================
% In web server mode the NFlow editor is a page of the main server: it must be
% served under /nflow/, and nflow() must not try to open a window.
binpath = modulepath('nelson', 'bin');
if ispc()
  nelson_web = [binpath, '/nelson-gui.exe'];
else
  nelson_web = [binpath, '/nelson-gui'];
end
if isfile(nelson_web) && ismodule('nflow_gui')
  script = [tempdir(), 'web_server_nflow_check.m'];
  filewrite(script, [ ...
    'try', char(10), ...
    '  [url, port] = getweburl();', char(10), ...
    '  page = webread([''http://localhost:'', int2str(port), ''/nflow/nflow.html''], weboptions(''ContentType'', ''text''));', char(10), ...
    '  assert(contains(page, ''webui.js''));', char(10), ...
    '  identifier = '''';', char(10), ...
    '  try, nflow(); catch ex, identifier = ex.identifier; end', char(10), ...
    '  assert(strcmp(identifier, ''Nelson:nflow_gui:serverMode''));', char(10), ...
    '  exit(0);', char(10), ...
    'catch ex', char(10), ...
    '  disp(ex.message);', char(10), ...
    '  exit(1);', char(10), ...
    'end', char(10)]);
  command = ['"', nelson_web, '" --web --quiet --no-user-startup --no-ipc --url localhost -f "', script, '"'];
  [status, output] = system(command, 120);
  rmfile(script);
  asserts.isequal(status, 0, output);
end
%=============================================================================
