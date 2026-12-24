package gen is
  generic (w : natural);

  type arr_t is array (natural range <>) of bit;
  subtype vec_t is arr_t (w - 1 downto 0);
  subtype small_t is integer range 0 to w;
  type rec_t is record
    b : bit;
    v : arr_t (w downto 1);
    s : small_t;
  end record;
  type mat_t is array (1 to 2) of vec_t;
end gen;
