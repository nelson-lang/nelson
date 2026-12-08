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
% An unnamed legend entry gets the first 'dataN' not used by the names of the
% entries, and keeps it in its DisplayName; an option ('show', 'hide', 'toggle',
% 'boxon', 'boxoff') creates a missing legend.
%=============================================================================
function test_legend_generated_names()
  f = figure('Visible', 'off');
  h = plot(rand(3));
  l = legend();
  drawnow();
  assert_isequal({h.DisplayName}, {'data1', 'data2', 'data3'});
  hold on;
  % AutoUpdate names a new series too
  h4 = plot(1:3);
  drawnow();
  assert_isequal(h4.DisplayName, 'data4');
  assert_isequal(l.String, {'data1', 'data2', 'data3', 'data4'});
  % a generated-looking String is written as given
  l.String = {'a', 'data9', 'c', 'd'};
  drawnow();
  assert_isequal({h.DisplayName, h4.DisplayName}, {'a', 'data9', 'c', 'd'});
  % names stay after the legend is deleted
  delete(l);
  h5 = plot(1:3);
  l = legend();
  assert_isequal(h5.DisplayName, 'data1');
  assert_isequal(l.String, {'a', 'data9', 'c', 'd', 'data1'});
  % a name given later in the list is kept free
  clf();
  h = plot(rand(3));
  h(2).DisplayName = 'data1';
  legend();
  assert_isequal({h.DisplayName}, {'data2', 'data1', 'data3'});
  clf();
  h = plot(rand(3));
  h(1).DisplayName = 'data3';
  l = legend(h(1:2));
  hold on;
  h3 = plot(1:2);
  assert_isequal({h(1:2).DisplayName, h3.DisplayName}, {'data3', 'data1', 'data2'});
  assert_isequal(h(3).DisplayName, '');
  % names given by a drawn legend survive a deleted series or a new legend
  clf();
  h = plot(rand(3));
  l = legend();
  drawnow();
  delete(h(1));
  assert_isequal({h(2:3).DisplayName}, {'data2', 'data3'});
  l = legend(h(2:3));
  assert_isequal(l.String, {'data2', 'data3'});
  % no names without a legend that shows them
  clf();
  h = plot(rand(2));
  legend('off');
  assert_isequal({h.DisplayName}, {'', ''});
  close(f);
  % every option but 'off' creates a missing legend
  options = {'show', 'hide', 'toggle', 'boxon', 'boxoff'};
  visible = {'on', 'off', 'on', 'on', 'on'};
  box = {'on', 'on', 'on', 'on', 'off'};
  for k = 1:numel(options)
    f = figure('Visible', 'off');
    h = plot(rand(2));
    legend(options{k});
    l = findobj(f, 'Type', 'legend');
    assert_isequal(numel(l), 1);
    assert_isequal(l.String, {'data1', 'data2'});
    assert_isequal(char(l.Visible), visible{k});
    assert_isequal(char(l.Box), box{k});
    assert_isequal({h.DisplayName}, {'data1', 'data2'});
    close(f);
  end
end
%=============================================================================
