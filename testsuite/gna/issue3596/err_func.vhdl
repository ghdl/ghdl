package err_func is
  function f (x : integer) return integer;
  constant c : integer := f (x => integer range 0 to 255);
end package err_func;
