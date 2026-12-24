package pkg is
  generic (
    type T;
    function neg (a : T) return T is <>;
    function "-"(a : T)    return T is neg;
    function id (a, b : T) return T is "-";
    function id2 (a : integer; b : bit) return bit is "-"
  );
end package;
