use std.textio.all;
entity filewrite01 is
  port (clk : in bit; d : in bit_vector (7 downto 0); i : in natural range 0 to 7; q : out bit);
end;
architecture behav of filewrite01 is
  type nat_file is file of natural;
begin
  process (clk)
    file f : text open write_mode is "filewrite01.txt";
    file g : nat_file open write_mode is "filewrite01.bin";
    variable s : string (1 to 2) := "ab";
  begin
    if clk'event and clk = '1' then
      if d (0) = '1' then s (1) := 'x'; end if;
      write (f, s);
      q <= d (0);
    end if;
  end process;
end;
