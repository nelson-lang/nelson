%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% A notebook kernel has no page that draws figures: getframe and a picture export
% say so. A vector export of a flat figure needs no pixels and still works.
executable = [modulepath('nelson', 'bin'), '/nelson-adv-cli'];
available = isfile(executable) || (ispc() && isfile([executable, '.exe']));
skip_testsuite(~available, ['Executable not found: ', executable]);
svgFile = [tempname(), '.svg'];
code = strjoin({'f = figure(''Visible'', ''off'');', ...
  'plot(1:3);', ...
  'try, getframe(f); disp(''FRAME DRAWN''); catch e, disp([''FRAME '', e.identifier]); end', ...
  'try, saveas(f, [tempname(), ''.png'']); disp(''PNG DRAWN''); catch e, disp([''PNG '', e.identifier]); end', ...
  ['try, saveas(f, ''', svgFile, '''); disp(''SVG WRITTEN''); catch e, disp([''SVG '', e.identifier]); end']}, newline);
requests = {struct('method', 'kernel.initialize', 'params', struct('client', 'test', 'protocolVersion', 1)), ...
  struct('method', 'notebook.execute', 'params', struct('code', code)), ...
  struct('method', 'kernel.shutdown', 'params', struct())};
frames = '';
for k = 1:numel(requests)
  request = requests{k};
  body = jsonencode(struct('jsonrpc', '2.0', 'id', k, 'method', request.method, 'params', request.params));
  frames = [frames, sprintf('Content-Length: %d\r\n\r\n', numel(unicode2native(body, 'UTF-8'))), body];
end
framesFile = [tempname(), '.txt'];
fileID = fopen(framesFile, 'wb');
fwrite(fileID, unicode2native(frames, 'UTF-8'));
fclose(fileID);
command = ['"', executable, '" --notebook-kernel < "', framesFile, '"'];
[status, output] = system(command, 120);
rmfile(framesFile);
assert_isequal(status, 0);
assert_istrue(contains(output, 'FRAME Nelson:graphics:figureDisplayRequired'));
assert_istrue(contains(output, 'PNG Nelson:graphics:figureDisplayRequired'));
assert_istrue(contains(output, 'SVG WRITTEN'));
assert_istrue(isfile(svgFile));
rmfile(svgFile);
%=============================================================================
