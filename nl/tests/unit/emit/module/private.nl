(sig M
  (type zoom (| (Zoom int)) private)
  (type tile (record (z : zoom) (x : int)) private)
  (val zoom : (-> int zoom))
  (val tile : (-> zoom int tile)))

(type zoom (| (Zoom int)))

(type tile (record (z : zoom) (x : int)))

(fn zoom ((n : int)) : zoom (Zoom (mod n 20)))

(fn tile ((z : zoom) (x : int)) : tile {z z x x})
