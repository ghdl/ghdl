package err_overload is
  function f (x : integer) return integer;
  function f (x : bit) return integer;
  constant c : integer := f (integer range 0 to 3);
end package err_overload;
