entity rangeattr01 is
  port (up : in bit_vector (2 to 5);
        down : in bit_vector (9 downto 3);
        r1, r2 : out bit_vector (7 downto 0));
end;

architecture behav of rangeattr01 is
  function bounds (v : bit_vector) return bit_vector is
    variable res : bit_vector (7 downto 0) := (others => '0');
    variable n : natural;
  begin
    n := v'range'left + 16 * v'range'right;
    if v'range'ascending then
      n := n + 1;
    end if;
    if v'reverse_range'ascending then
      n := n + 2;
    end if;
    n := n + v'range'high - v'range'low + v'reverse_range'left
      - v'reverse_range'right;
    for i in 0 to 7 loop
      if n mod 2 = 1 then
        res (i) := '1';
      end if;
      n := n / 2;
    end loop;
    return res;
  end;
begin
  r1 <= bounds (up);
  r2 <= bounds (down);
end;
