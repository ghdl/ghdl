use std.textio.all;
entity filewrite03 is
  port (clk : in bit; d : in bit_vector (7 downto 0); i : in natural range 0 to 7; q : out bit);
end;
architecture behav of filewrite03 is
  type nat_file is file of natural;
begin
  process (clk)
    file f : text open write_mode is "filewrite03.txt";
    file g : nat_file open write_mode is "filewrite03.bin";
  begin
    if clk'event and clk = '1' then
      write (g, i);
      q <= d (0);
    end if;
  end process;
end;
