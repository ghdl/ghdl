--  Maximum and minimum as actual of a procedure called by a process.
entity arrmax02 is
end arrmax02;

architecture behav of arrmax02 is
  signal s : bit_vector (7 downto 0);
begin
  process
    variable a : bit_vector (7 downto 0) := x"a5";
    variable b : bit_vector (0 to 7) := x"b0";

    procedure send (v : bit_vector) is
    begin
      s <= v;
      wait for 1 ns;
    end send;
  begin
    send (maximum (a, b));
    assert s = x"b0" severity failure;
    send (minimum (a, b));
    assert s = x"a5" severity failure;
    wait;
  end process;
end behav;
