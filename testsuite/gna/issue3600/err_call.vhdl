package err_call is
  function f (x : integer) return integer;
  constant c : integer := f (integer range 0 to 3);
end package err_call;
