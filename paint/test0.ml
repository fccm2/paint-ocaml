module Fld = struct
  let fld f init n =
    let rec aux d temp_res =
      if d>=n then temp_res else
      let res_next = f d temp_res in
      aux (d+1) res_next
    in
    aux 0 init
end
module P = Paint
let () =
  let mg = P.new_img () in
  let mg = P.add_clr 0 (1, 0, 0) mg in
  let mg = P.add_clr 1 (0, 0, 1) mg in

  let mg = Fld.fld (fun i mg -> P.add_pnt (i, 0) 0 mg) mg 10 in
  let mg = Fld.fld (fun j mg -> P.add_pnt (j, 1) 1 mg) mg 10 in

  P.print_img (0, 0, 100, 80) mg
