--  Generic package associated by default.
package instopen02_pkg is
  generic (n : positive);
  subtype bv_t is bit_vector (n - 1 downto 0);
end instopen02_pkg;

entity instopen02_sub is
  generic (width : positive;
           package p is new work.instopen02_pkg generic map (n => width));
  port (i : in p.bv_t;
        o : out p.bv_t);
end instopen02_sub;

architecture behav of instopen02_sub is
begin
  o <= not i;
end behav;

entity instopen02 is
  port (i : in bit_vector (3 downto 0);
        o : out bit_vector (3 downto 0));
end instopen02;

architecture behav of instopen02 is
begin
  dut : entity work.instopen02_sub
    generic map (width => 4)
    port map (i => i, o => o);
end behav;
