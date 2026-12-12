%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
reset(groot());
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
plot(1:10, (1:10) .^ 2, 'r-', 'LineWidth', 2);
hold on;
patch([2 4 3], [20 20 60], 'g');
title('Title');
xlabel('x');
%=============================================================================
% -depsc: level 3 EPS cut to what is drawn, a figure pixel being 0.75 point
base = tempname();
print(f, base, '-depsc');
filename = [base, '.eps'];
asserts.istrue(isfile(filename));
text = fileread(filename);
rmfile(filename);
asserts.istrue(startsWith(text, '%!PS-Adobe-3.0 EPSF-3.0'));
asserts.istrue(contains(text, '%%LanguageLevel: 3'));
asserts.istrue(contains(text, '%%EOF'));
box = sscanf(text(strfind(text, '%%BoundingBox:') + 14:end), '%d', 4)';
asserts.isequal(box(1:2), [0 0]);
% the plot box and its labels, without the margins of the figure
asserts.istrue(box(3) > 330 && box(3) < 380);
asserts.istrue(box(4) > 270 && box(4) < 310);
asserts.istrue(contains(text, '/ColorMode 0 def'));
% the red line and the green patch keep their colors
asserts.istrue(contains(text, [char(10), '1 0 0 RG']));
asserts.istrue(contains(text, [char(10), '0 1 0 rg']));
asserts.istrue(contains(text, '(Title) Tj'));
%=============================================================================
% -deps: black lines and texts, gray fills
filename = [tempname(), '.eps'];
print(f, filename, '-deps');
text = fileread(filename);
rmfile(filename);
asserts.istrue(contains(text, '/ColorMode 2 def'));
%=============================================================================
% saveas: '.eps' is black and white, 'epsc' in color, the extension is added
filename = [tempname(), '.eps'];
saveas(f, filename);
asserts.istrue(contains(fileread(filename), '/ColorMode 2 def'));
rmfile(filename);
base = tempname();
saveas(f, base, 'epsc');
asserts.istrue(contains(fileread([base, '.eps']), '/ColorMode 0 def'));
rmfile([base, '.eps']);
%=============================================================================
% exportgraphics: color, or gray levels
filename = [tempname(), '.eps'];
exportgraphics(f, filename);
asserts.istrue(contains(fileread(filename), '/ColorMode 0 def'));
exportgraphics(f, filename, 'Colorspace', 'gray');
asserts.istrue(contains(fileread(filename), '/ColorMode 1 def'));
rmfile(filename);
%=============================================================================
% -dmeta: an enhanced metafile of the whole figure, on Windows
if ispc()
  base = tempname();
  print(f, base, '-dmeta');
  filename = [base, '.emf'];
  asserts.istrue(isfile(filename));
  fid = fopen(filename, 'r');
  header = fread(fid, 22, 'int32=>double')';
  fclose(fid);
  rmfile(filename);
  % record type 1, the ' EMF' signature, a frame of 560 x 420 pixels in 0.01 mm
  asserts.isequal(header(1), 1);
  asserts.isequal(header(11), double(typecast(uint8(' EMF'), 'int32')));
  asserts.isapprox(header(9:10), [559 419] * 2540 / 96, 1e-3);
  filename = [tempname(), '.emf'];
  saveas(f, filename);
  asserts.istrue(isfile(filename));
  rmfile(filename);
else
  assert_checkerror('print(f, tempname(), ''-dmeta'')', ...
    getString(message('Nelson:print:metaWindowsOnly')), 'Nelson:print:metaWindowsOnly');
end
%=============================================================================
% -clipboard takes a driver and no file name
assert_checkerror('print(f, ''-clipboard'')', ...
  getString(message('Nelson:print:clipboardDriverExpected')), 'Nelson:print:clipboardDriverExpected');
assert_checkerror('print(f, ''-clipboard'', ''-dpng'')', ...
  getString(message('Nelson:print:clipboardDriver')), 'Nelson:print:clipboardDriver');
assert_checkerror('print(f, ''a.png'', ''-clipboard'', ''-dbitmap'')', ...
  getString(message('Nelson:print:clipboardFilename')), 'Nelson:print:clipboardFilename');
close(f);
%=============================================================================
