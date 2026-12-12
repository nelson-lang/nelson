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
if ~ismodule('compiler')
  addmodule(fullfile(nelsonroot(), 'modules', 'compiler'), 'compiler');
end
directory = tempname();
mkdir(directory);
cleanup = onCleanup(@() rmdir(directory, 's'));
previousUserPath = userpath();
userpath('clear');
restoreUserPath = onCleanup(@() userpath(previousUserPath));
entry = fullfile(directory, 'nc_relay_entry.m');
relay = fullfile(directory, 'nc_relay.m');
write_lines(fullfile(directory, 'nc_text_callback.m'), {'function nc_text_callback(varargin)', 'end'});
%=============================================================================
% nc_relay passes the property names it gets on to set, from its argument 2 on.
write_lines(relay, {'function nc_relay(h, varargin)', ...
  'set(h, ''Visible'', ''on'', varargin{:});', 'end'});
safeCalls = {
  'nc_relay(h);'
  'nc_relay(h, ''Color'', ''r'', ''LineWidth'', 2);'
  'nc_relay(h, {''Color'', ''Tag''}, {''r'', ''x''});'
  'nc_relay(h, [''Line'', ''Width''], [1, -2]);'
  'nc_relay(h, ''Tag'', ["a", "b"], ''UserData'', {}, ''UserData'', @nc_text_callback);'
  'nc_relay(gca(), ''Tag'', [], ''UserData'', {{''x''}});'
  'f = @() nc_relay(h, ''Tag'', ''x'');'
  'nc_relay h Tag x'
};
for k = 1:numel(safeCalls)
  write_lines(entry, {'function nc_relay_entry(h)', safeCalls{k}, 'end'});
  plan = jsondecode(nelson.compiler.internal.plan('link', entry));
  asserts.istrue(plan.complete);
  asserts.isfalse(plan.dynamicFallback);
  relays = find_edges(plan, 'kind', 'relay');
  asserts.isequal(numel(relays), 1);
  asserts.isequal(relays{1}.name, 'nc_relay');
  asserts.isequal(relays{1}.positions(:)', [2, 2, 2]);
end
% A value that may be or may hold a callback name at argument 2 or later, a
% list of any length, or a call that does not show its arguments.
unsafeCalls = {
  'nc_relay(h, ''ButtonDownFcn'', ''nc_text_callback;'');'
  'nc_relay(h, ''Tag'', ''x'', ''ButtonDownFcn'', @nc_text_callback);'
  'nc_relay(h, property, ''x'');'
  'nc_relay(h, ''Tag'', property);'
  'nc_relay(h, args{:});'
  'nc_relay(h, s.name, ''x'');'
  'nc_relay(h, [''ButtonDown'', ''Fcn''], ''x'');'
  'nc_relay(h, {''ButtonDownFcn''}, {''x''});'
  'nc_relay(h, ["Tag", "ButtonDownFcn"], {''x'', ''y''});'
  'f = @nc_relay;'
  'cellfun(@nc_relay, {h});'
  'nc_relay h ButtonDownFcn nc_text_callback'
};
for k = 1:numel(unsafeCalls)
  write_lines(entry, {'function nc_relay_entry(h, property, args, s)', unsafeCalls{k}, 'end'});
  plan = jsondecode(nelson.compiler.internal.plan('link', entry));
  asserts.istrue(plan.complete);
  asserts.istrue(plan.dynamicFallback);
  asserts.istrue(any(endsWith(string({plan.files.source}), '/nc_text_callback.m')));
end
% The application calls its entry function with any arguments.
write_lines(entry, {'function nc_relay_entry(h, varargin)', 'set(h, varargin{:});', 'end'});
plan = jsondecode(nelson.compiler.internal.plan('link', entry));
asserts.istrue(plan.dynamicFallback);
fallbacks = find_edges(plan, 'kind', 'dynamic-fallback');
asserts.istrue(any(cellfun(@(edge) isfield(edge, 'relay'), fallbacks)));
%=============================================================================
% A relay function that may build a callback name from its arguments, or
% from its own texts, keeps the set call dynamic.
write_lines(entry, {'function nc_relay_entry(h)', 'nc_relay(h, ''ButtonDownFcnX'', ''x'');', 'end'});
dynamicBodies = {
  {'function nc_relay(h, name, value)', 'set(h, name(1:end-1), value);'}
  {'function nc_relay(h, name, value)', 'name(end) = [];', 'set(h, name, value);'}
  {'function nc_relay(h, name, value)', 'set(h, [name, ''Fcn''], value);'}
  {'function nc_relay(h, name, value)', 'set(h, upper(name), value);'}
  {'function nc_relay(h, name, value)', 's = struct(name, value);', 'set(h, s);'}
  {'function nc_relay(h, name, value)', 'names = {name, ''ButtonDownFcn''};', 'set(h, names{2}, value);'}
  {'function nc_relay(h, varargin)', 'args = varargin;', 'args{1} = ''ButtonDownFcn'';', 'set(h, args{:});'}
  {'function nc_relay(h, varargin)', 'set(h, [varargin{:}], 1);'}
  {'function nc_relay(h, varargin)', 'helper = @set_names;', 'helper(h, varargin{:});', 'end', ...
    'function set_names(h, varargin)', 'set(h, varargin{:});'}
};
for k = 1:numel(dynamicBodies)
  write_lines(relay, [dynamicBodies{k}, {'end'}]);
  plan = jsondecode(nelson.compiler.internal.plan('link', entry));
  asserts.istrue(plan.complete);
  asserts.istrue(plan.dynamicFallback);
  asserts.istrue(isempty(find_edges(plan, 'kind', 'relay')));
end
%=============================================================================
% Like title: a graphics object first takes the property names from argument
% 3 on, a text first from argument 2 on.
write_lines(relay, {'function nc_relay(varargin)', ...
  'if isgraphics(varargin{1})', ...
  '  set(varargin{1}, ''Tag'', varargin{2}, varargin{3:end});', ...
  'elseif ischar(varargin{1})', ...
  '  set(gca(), ''Tag'', varargin{1}, varargin{2:end});', ...
  'else', ...
  '  error(''nc:relay'', ''Graphics object or text expected.'');', ...
  'end', 'end'});
for call = {'nc_relay(gca, label);', 'nc_relay(subplot(2, 1, 1), label);', 'nc_relay(''label'');'}
  write_lines(entry, {'function nc_relay_entry(h, label)', call{1}, 'end'});
  plan = jsondecode(nelson.compiler.internal.plan('link', entry));
  asserts.istrue(plan.complete);
  asserts.isfalse(plan.dynamicFallback);
  % subplot itself relays property names (from argument 4): keep nc_relay
  relays = find_edges(plan, 'kind', 'relay');
  relays = relays(cellfun(@(edge) strcmp(edge.name, 'nc_relay'), relays));
  asserts.isequal(numel(relays), 1);
  asserts.isequal(relays{1}.positions(:)', [2, 2, 3]);
end
write_lines(entry, {'function nc_relay_entry(h, label)', 'nc_relay(h, label);', 'end'});
plan = jsondecode(nelson.compiler.internal.plan('link', entry));
asserts.istrue(plan.dynamicFallback);
% gca of the application may return anything.
write_lines(fullfile(directory, 'gca.m'), {'function h = gca()', 'h = ''ButtonDownFcn'';', 'end'});
write_lines(entry, {'function nc_relay_entry(h, label)', 'nc_relay(gca, label);', 'end'});
plan = jsondecode(nelson.compiler.internal.plan('link', entry));
asserts.istrue(plan.dynamicFallback);
delete(fullfile(directory, 'gca.m'));
% Nor may the type tests the relay was judged with be the application's own.
write_lines(fullfile(directory, 'isgraphics.m'), {'function tf = isgraphics(varargin)', 'tf = true;', 'end'});
plan = jsondecode(nelson.compiler.internal.plan('link', entry));
asserts.istrue(plan.dynamicFallback);
asserts.istrue(any(cellfun(@(e) strcmp(e.name, 'isgraphics'), find_edges(plan, 'kind', 'dynamic-fallback'))));
delete(fullfile(directory, 'isgraphics.m'));
%=============================================================================
% A script runs in the workspace of its caller: it may change the variables
% the property names come from.
write_lines(fullfile(directory, 'nc_setup_script.m'), {'name = ''ButtonDownFcn'';'});
scriptBodies = {
  {'function nc_relay(h, name, value)', 'nc_setup_script;', 'set(h, name, value);'}
  {'function nc_relay(h, unused, value)', 'name = ''Tag'';', 'nc_setup_script();', 'set(h, name, value);'}
};
write_lines(entry, {'function nc_relay_entry(h)', 'nc_relay(h, ''Tag'', ''x'');', 'end'});
for k = 1:numel(scriptBodies)
  write_lines(relay, [scriptBodies{k}, {'end'}]);
  plan = jsondecode(nelson.compiler.internal.plan('link', entry));
  asserts.istrue(plan.complete);
  asserts.istrue(plan.dynamicFallback);
  asserts.istrue(any(endsWith(string({plan.files.source}), '/nc_text_callback.m')));
end
write_lines(fullfile(directory, 'nc_setup_script.m'), {'function nc_setup_script()', 'end'});
plan = jsondecode(nelson.compiler.internal.plan('link', entry));
asserts.isfalse(plan.dynamicFallback);
clear restoreUserPath cleanup;
%=============================================================================
function write_lines(filename, lines)
  fid = fopen(filename, 'wt');
  fprintf(fid, '%s\n', lines{:});
  fclose(fid);
end
%=============================================================================
function found = find_edges(plan, field, value)
  found = {};
  for k = 1:numel(plan.edges)
    if iscell(plan.edges)
      item = plan.edges{k};
    else
      item = plan.edges(k);
    end
    if isfield(item, field) && strcmp(item.(field), value)
      found{end + 1} = item;
    end
  end
end
%=============================================================================
