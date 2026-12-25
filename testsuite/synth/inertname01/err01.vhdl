--  Not allowed for ports of mode out.
entity err01_sub is
  port (o : out bit);
end err01_sub;

architecture behav of err01_sub is
begin
  o <= '1';
end behav;

entity err01 is
end err01;

architecture behav of err01 is
  signal v : bit_vector (3 downto 0);
  signal i : natural range 0 to 3;
begin
  dut : entity work.err01_sub port map (o => v (i));
end behav;
