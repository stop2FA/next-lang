let run handler =
  List.iter
    (fun (stamp, path) ->
      print_endline (Printf.sprintf "%s -> %s" path (Nl_rt.Html.to_string (handler stamp (Nl_rt.Req.of_string path)))))
    [ (0., "/a"); (10., "/b"); (20., "/a"); (3600001., "/a"); (3600002., "/a") ]
