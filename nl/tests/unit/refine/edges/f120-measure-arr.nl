(type r (record (a : (array int))))
(measure m ((x : r)) : int (match x ({a} (Array.get! a 5))))
