#!/usr/bin/env bash
# routes-client: run.sh passes <nl> <out>; the emitted JavaScript of the program
# (<out>/_build/default/bin/out/src/main.mjs) holds the three routes as Route.make applications over their literal
# patterns, and the derived codecs (to-req-json / of-req-json of the reply, route-params of each params record).
set -u
js="$2/_build/default/bin/out/src/main.mjs"
[ -f "$js" ] || { echo "no $js"; exit 1; }
for needle in \
  'Nl_rt.Route.make(/* Get */ 0, "/todos", list_params_route_params, reply_to_req_json, reply_of_req_json)' \
  'Nl_rt.Route.make(/* Post */ 2, "/todos", create_params_route_params, reply_to_req_json, reply_of_req_json)' \
  'Nl_rt.Route.make(/* Post */ 2, "/todos/:id/done", done_params_route_params, reply_to_req_json, reply_of_req_json)' \
  'function reply_to_req_json(' 'function reply_of_req_json(' 'function todo_item_to_req_json(' 'function todo_item_of_req_json(' \
  'const list_params_route_params = Nl_rt_core.Route_core.make(' 'const create_params_route_params = Nl_rt_core.Route_core.make(' \
  'const done_params_route_params = Nl_rt_core.Route_core.make('; do
  grep -qF "$needle" "$js" || { echo "missing in main.mjs: $needle"; exit 1; }
done
