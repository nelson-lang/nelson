%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--WEIGHT 4-->
% Closing the desktop ends the session: the code that runs stops, its figures
% close and no nelson-gui or webview process is left.
%=============================================================================
if ~ispc()
  return
end
%=============================================================================
nelson_exe = [modulepath('nelson', 'bin'), '/nelson-gui.exe'];
if ~isfile(nelson_exe)
  return
end
script = fullfile(modulepath('gui'), 'tests', 'test_gui_close_desktop_running_code.ps1');
figure_command = 'f = figure(''Name'', ''close-desktop'', ''NumberTitle'', ''off''); ';
%=============================================================================
% animation loop that never ends by itself
nelson_command = [figure_command, 't = 0; while true, t = t + 1; ', ...
  'plot(sin((1:100) / 10 + t / 10)); drawnow(); pause(0.05); end'];
check_close_desktop(script, nelson_exe, nelson_command);
%=============================================================================
% loop that catches every error
nelson_command = [figure_command, 'while true, try, plot(rand(1, 10)); drawnow(); ', ...
  'pause(0.05); catch, end, end'];
check_close_desktop(script, nelson_exe, nelson_command);
%=============================================================================
% timer animation, the interpreter waits at the prompt
nelson_command = [figure_command, 'h = plot(1:100); tm = timer(''ExecutionMode'', ', ...
  '''fixedRate'', ''Period'', 0.02, ''TimerFcn'', @(~, ~) set(h, ''YData'', rand(1, 100))); ', ...
  'start(tm); keyboard'];
check_close_desktop(script, nelson_exe, nelson_command);
%=============================================================================
% input() waiting for an answer
nelson_command = [figure_command, 'plot(1:10); drawnow(); x = input(''value? ''); ', ...
  'while true, pause(0.1); end'];
check_close_desktop(script, nelson_exe, nelson_command);
%=============================================================================
function check_close_desktop(script, nelson_exe, nelson_command)
  command = ['powershell -NoProfile -NonInteractive -ExecutionPolicy Bypass -File "', script, ...
    '" -Executable "', nelson_exe, '" -FigureName "close-desktop" -Command "', nelson_command, '"'];
  [status, output] = system(command, 240);
  asserts.isequal(status, 0, [nelson_command, newline, output]);
end
%=============================================================================
