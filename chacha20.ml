let rotl x n =Int32.(logor(shift_left x n)(shift_right_logical x(32-n)))

let quarter s a b c d =
  let mix x y z n =
    s.(x)<-Int32.add s.(x) s.(y);
    s.(z)<-rotl(Int32.logxor s.(z) s.(x))n in
  mix a b d 16;mix c d b 12;mix a b d 8;mix c d b 7

let block key nonce counter =
  let word str i =String.get_int32_le str(4*i) in
  let init =Array.init 16(fun i->
    if i<4 then word"expand 32-byte k"i
    else if i<12 then word key(i-4)
    else if i=12 then counter
    else word nonce(i-13)) in
  let s = Array.copy init in
  for _ =1 to 10 do
    List.iter(fun(a,b,c,d)->quarter s a b c d)
      [0,4,8,12;1,5,9,13;2,6,10,14;3,7,11,15;
       0,5,10,15;1,6,11,12;2,7,8,13;3,4,9,14]
  done;
  let out =Bytes.create 64 in
  Array.iteri(fun i w->Bytes.set_int32_le out(4*i)(Int32.add w init.(i)))s;
  out

let crypt key nonce msg =
  let ks =ref Bytes.empty in
  String.mapi(fun i c->
    if i mod 64=0 then ks:=block key nonce(Int32.of_int(1+i/64));
    Char.chr(Char.code c lxor Bytes.get_uint8 !ks(i mod 64)))msg

let of_hex h =String.init(String.length h/2)(fun i->
  Char.chr(int_of_string("0x"^String.sub h(2*i)2)))

let to_hex s =String.concat""(List.map(fun c->
  Printf.sprintf"%02x"(Char.code c))(List.of_seq(String.to_seq s)))

let () =
  let key =of_hex"c39ea6608773c614ffb5dfcda65d8ff2a79d144959a88a5301e3fddd5eed3db0" in
  let nonce = of_hex"63da513ecd51e570e24b3a3a" in
  let secret =crypt key nonce"mistook the poison for medicine" in
  print_endline(to_hex secret);
  print_endline(crypt key nonce secret)
