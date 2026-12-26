--  This is a latch: the initial value is not the assigned value.
entity latchcst02 is
  port (rst : in bit;
        q : out bit);
end latchcst02;

architecture rtl of latchcst02 is
  signal v : bit := '0';
begin
  process (rst)
  begin
    if rst = '1' then
      v <= '1';
    end if;
  end process;

  q <= v;
end rtl;
