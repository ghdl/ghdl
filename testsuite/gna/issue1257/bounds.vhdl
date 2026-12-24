entity bounds is
  generic (n : natural := 1);
end;

architecture behav of bounds is
  signal left : bit_vector (1 downto 0);
  signal right : bit_vector (n + 1 downto 0);
  signal sb : natural range 0 to 255;

  procedure p (x : bit_vector (0 to 7)) is
  begin
    null;
  end p;
begin
  process
    subtype byte is natural range 0 to 255;
    variable v : bit_vector (1 to 4);
    variable b : byte;
    variable k : natural := 5;
  begin
    case n is
      when 1 =>
        left <= right;                      -- length 3
      when 2 =>
        v := right;                         -- no error
      when 3 =>
        v := right;                         -- length 5
      when 4 =>
        left <= right after 1 ns;           -- length 6
      when 5 =>
        p (right);                          -- length 7
      when 6 =>
        b := k * 60;                        -- value 300
      when 7 =>
        sb <= k * (-1);                     -- value -5
      when others =>
        report integer'image (byte (300 + n));
    end case;
    wait;
  end process;
end;
