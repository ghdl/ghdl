--  Path names in constants (evaluated during elaboration).
entity pathname01_sub is
  generic (path, inst : string);
end pathname01_sub;

architecture behav of pathname01_sub is
  constant c : natural := 0;
  constant p : string := c'path_name;
  constant i : string := c'instance_name;
begin
  assert p = path report p severity failure;
  assert i = inst report i severity failure;
end behav;

entity pathname01 is
end pathname01;

architecture behav of pathname01 is
  component pathname01_sub is
    generic (path, inst : string);
  end component;
begin
  u1 : entity work.pathname01_sub
    generic map (":pathname01:u1:c",
                 ":pathname01(behav):u1@pathname01_sub(behav):c");

  u2 : pathname01_sub
    generic map (":pathname01:u2:c",
                 ":pathname01(behav):u2@pathname01_sub(behav):c");

  g : for i in 1 to 1 generate
    b : block
    begin
      u3 : entity work.pathname01_sub
        generic map (":pathname01:g(1):b:u3:c",
                     ":pathname01(behav):g(1):b:u3@pathname01_sub(behav):c");
    end block;
  end generate;
end behav;
