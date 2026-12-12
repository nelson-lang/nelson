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
% exportapp writes a uifigure (with UI components) to an image file
%=============================================================================
fig = uifigure('Visible', 'off', 'Position', [100 100 400 300]);
uibutton(fig, 'Text', 'Hello', 'Position', [100 130 120 30]);
drawnow();
pngName = [tempname(), '.png'];
exportapp(fig, pngName);
assert_istrue(isfile(pngName));
img = imread(pngName);
assert_isequal(size(img, 1), 300);
assert_isequal(size(img, 2), 400);
rmfile(pngName);
%=============================================================================
% exportapp matches the getframe capture of the same figure
%=============================================================================
frame = getframe(fig);
pngName2 = [tempname(), '.png'];
exportapp(fig, pngName2);
assert_isequal(imread(pngName2), frame.cdata);
rmfile(pngName2);
%=============================================================================
% filename accepts a string scalar
%=============================================================================
pngName3 = [tempname(), '.png'];
exportapp(fig, string(pngName3));
assert_istrue(isfile(pngName3));
rmfile(pngName3);
%=============================================================================
% a PDF file is a page of the size of the figure, 0.75 point a pixel, holding its picture
% drawn at twice that resolution
%=============================================================================
pdfName = [tempname(), '.pdf'];
exportapp(fig, pdfName);
fid = fopen(pdfName, 'rb');
pdf = fread(fid, Inf, 'uint8=>char')';
fclose(fid);
pdf(pdf == char(0)) = char(1);
assert_istrue(startsWith(pdf, '%PDF-'));
assert_istrue(contains(pdf, '/MediaBox [0 0 300 225]'));
assert_istrue(contains(pdf, '/Width 800 /Height 600'));
rmfile(pdfName);
% the extension decides the format, whatever its case
jpgName = [tempname(), '.JPG'];
exportapp(fig, jpgName);
img = imread(jpgName);
assert_isequal(size(img, 1), 300);
rmfile(jpgName);
delete(fig);
%=============================================================================
% error paths
%=============================================================================
assert_checkerror('exportapp()', getString(message('Nelson:narginchk:notEnoughInputs')));
assert_checkerror('exportapp(42, ''out.png'')', getString(message('Nelson:exportapp:invalidFigure')));
fig2 = uifigure('Visible', 'off');
assert_checkerror('exportapp(fig2)', getString(message('Nelson:narginchk:notEnoughInputs')));
assert_checkerror('exportapp(fig2, 42)', getString(message('Nelson:exportapp:invalidFilename')));
msg = sprintf(getString(message('Nelson:exportapp:invalidFormat')), 'svg');
assert_checkerror('exportapp(fig2, [tempname(), ''.svg''])', msg, 'Nelson:exportapp:invalidFormat');
delete(fig2);
close all
%=============================================================================
