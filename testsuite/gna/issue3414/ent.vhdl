entity ent is
end entity ent;

architecture rtl of ent is
  signal s : bit_vector(1 downto 0) := "10";
  signal b : bit := '1';
begin
end architecture rtl;

entity tb is
end entity tb;

architecture sim of tb is
  --  Alias of an external name in a subprogram, with its own subtype.
  procedure check (v : bit_vector (1 downto 0)) is
    alias a is <<signal ent_inst.s : bit_vector(1 downto 0)>>;
    alias b is <<signal ent_inst.b : bit>>;
  begin
    assert a = v report "bad value for a" severity failure;
    assert a (1) = v (1) and a'length = 2 severity failure;
    assert b = '1' severity failure;
  end procedure check;

  procedure set (v : bit_vector (1 downto 0)) is
    alias a is <<signal ent_inst.s : bit_vector(1 downto 0)>>;
  begin
    a <= force v;
  end procedure set;
begin
  process
    procedure local is
      alias a is <<signal ent_inst.s : bit_vector(1 downto 0)>>;
    begin
      assert a = "01" severity failure;
    end procedure local;
  begin
    check ("10");
    set ("01");
    wait for 1 ns;
    check ("01");
    local;
    wait;
  end process;

  ent_inst : entity work.ent;
end architecture sim;
