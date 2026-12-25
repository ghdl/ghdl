--  Bounds of allocated objects.
entity accbnd01 is
end;

architecture behav of accbnd01 is
  subtype vec4 is bit_vector (3 downto 0);
  type vec4_acc is access vec4;
  type vec_acc is access bit_vector;

  type cell;
  type link is access cell;
  type cell is record
    val : bit;
    succ : link;
  end record;
begin
  process
    subtype rev4 is bit_vector (1 to 4);
    variable p : vec4_acc;
    variable q : vec_acc;
    variable l : link := new cell;
  begin
    --  Static attributes with an explicit dereference.
    p := new vec4'("0110");
    assert p.all'length = 4 and p.all'left = 3 severity failure;
    assert p'right = 0 and not p.all'ascending severity failure;

    --  The bounds are those of the designated subtype.
    p := new rev4'("0011");
    for i in p.all'range loop
      assert p (i) = p.all (i) severity failure;
    end loop;
    assert p (0) = '1' and p (3) = '0' severity failure;
    p := new rev4;
    p.all (3 downto 2) := "11";
    assert p.all = "1100" severity failure;

    q := new rev4'("1000");
    assert q'left = 1 and q (1) = '1' severity failure;

    --  Access to an incomplete type.
    l.succ := new cell'(val => '1', succ => l);
    assert l.succ.val = '1' and l.succ.succ = l severity failure;
    report "done";
    wait;
  end process;
end behav;
