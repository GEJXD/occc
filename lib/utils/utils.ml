module ListUtil = struct
  let rec max cmp = function
    | [] -> failwith "ListUtil.max: empty list"
    | [ x ] -> x
    | h :: t ->
        let res = max cmp t in
        let c = cmp h res in
        if c > 0 then h else res

  let rec take_drop n = function
    | h :: t when n > 0 ->
        let take, remain = take_drop (n - 1) t in
        (h :: take, remain)
    | lst -> ([], lst)
end
