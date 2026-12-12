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
% DataTipRows lists the rows of a data tip: dataTipTextRow(label, value, format).
% Until set, it reads the X/Y(/Z) rows of the series; once set, a picked point shows
% those rows.
%=============================================================================
function test_datatip_rows()
  r = dataTipTextRow('T', [10 20 30]);
  assert_isequal(class(r), 'nelson.graphics.datatip.DataTipTextRow');
  assert_isequal(r.Label, 'T');
  assert_isequal(r.Value, [10 20 30]);
  assert_isequal(r.Format, 'auto');
  r = dataTipTextRow("Idx", 'XData', '%.2f');
  assert_isequal(r.Label, 'Idx');
  assert_isequal(r.Format, '%.2f');
  assert_isequal(properties(r), {'Label'; 'Value'; 'Format'});
  assert_checkerror('dataTipTextRow(1, 2)', 'Label must be a string scalar or a character vector.');
  assert_checkerror('dataTipTextRow(''A'', 2, 3)', 'Invalid data tip format.');
  assert_checkerror('dataTipTextRow(''A'')', 'Not enough input arguments.');
  %---------------------------------------------------------------------------
  f = figure('Visible', 'off', 'Position', [100 100 400 300]);
  ax = axes('Parent', f, 'Position', [0.1 40 / 300 0.8 200 / 300]);
  set(ax, 'XLim', [0 10], 'YLim', [0 100]);
  h = line('Parent', ax, 'XData', [0 5 10], 'YData', [0 50 100]);
  rows = h.DataTipTemplate.DataTipRows;
  assert_isequal(size(rows), [2 1]);
  assert_isequal({rows.Label}, {'X', 'Y'});
  assert_isequal({rows.Value}, {'XData', 'YData'});
  % without rows of its own, a pick reports the position only
  drawnow();
  nelson.graphics.internal.webDisplayList(f);
  point = jsondecode(nelson.graphics.internal.webFigurePick(f, 200, 140));
  assert_isequal(point.index, 2);
  assert_isfalse(isfield(point, 'rows'));
  %---------------------------------------------------------------------------
  h.DataTipTemplate.DataTipRows(end + 1) = dataTipTextRow('Speed', [1.5 2.25 3]);
  h.DataTipTemplate.DataTipRows(end + 1) = dataTipTextRow('Name', {'a', 'b', 'c'});
  h.DataTipTemplate.DataTipRows(end + 1) = dataTipTextRow('Cost', [10 20 30], 'usd');
  h.DataTipTemplate.DataTipRows(1).Format = '%.2f';
  assert_isequal(numel(h.DataTipTemplate.DataTipRows), 5);
  point = jsondecode(nelson.graphics.internal.webFigurePick(f, 200, 140));
  labels = arrayfun(@(k) point.rows(k).label, 1:numel(point.rows), 'UniformOutput', false);
  values = arrayfun(@(k) point.rows(k).value, 1:numel(point.rows), 'UniformOutput', false);
  assert_isequal(labels, {'X', 'Y', 'Speed', 'Name', 'Cost'});
  assert_isequal(values, {'5.00', '50', '2.25', 'b', '$20.00'});
  % datetime, duration and categorical values show as their text
  h.DataTipTemplate.DataTipRows(end + 1) = dataTipTextRow('T', datetime(2020, 1, 1:3));
  h.DataTipTemplate.DataTipRows(end + 1) = dataTipTextRow('D', hours(1:3));
  h.DataTipTemplate.DataTipRows(end + 1) = dataTipTextRow('C', categorical({'lo', 'hi', 'lo'}));
  h.DataTipTemplate.DataTipRows(end + 1) = dataTipTextRow('S', ["a" "b" "c"]);
  point = jsondecode(nelson.graphics.internal.webFigurePick(f, 200, 140));
  values = arrayfun(@(k) point.rows(k).value, 6:numel(point.rows), 'UniformOutput', false);
  assert_isequal(values, {'02-Jan-2020', '2 hr', 'hi', 'b'});
  h.DataTipTemplate.DataTipRows(6:9) = [];
  %---------------------------------------------------------------------------
  msg = '';
  try
    h.DataTipTemplate.DataTipRows = 5;
  catch e
    msg = e.message;
  end
  assert_istrue(endsWith(msg, 'DataTipRows must be an array of dataTipTextRow values.'));
  %---------------------------------------------------------------------------
  % a series with Z data adds a Z row
  s = surf(axes(figure('Visible', 'off')), peaks(5));
  rows = s.DataTipTemplate.DataTipRows;
  assert_isequal({rows.Label}, {'X', 'Y', 'Z'});
  assert_isequal({rows.Value}, {'XData', 'YData', 'ZData'});
  close all
end
%=============================================================================
