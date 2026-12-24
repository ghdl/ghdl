entity ent is
end entity ent;

architecture rtl of ent is
  signal s : bit_vector(1 downto 0);
begin
end architecture rtl;

entity tb is
end entity tb;

architecture sim of tb is
  procedure p is
    alias a is <<signal ent_inst.s : bit_vector(1 downto 0)>>;
    alias b is <<signal ent_inst.s : bit_vector(1 downto 0)>>;
  begin
  end procedure p;
begin
  process
  begin
    p;
    wait;
  end process;

  ent_inst : entity work.ent;
end architecture sim;
