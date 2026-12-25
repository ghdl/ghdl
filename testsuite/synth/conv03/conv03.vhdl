use work.pkg_conv03.all;

entity conv03 is
  port (i : in rec_t;
        im : in mat_t;
        ib : in bv1_t;
        ip : in pos_t;
        o : out rec_t;
        om : out mat_t;
        ob : out bv1_t;
        op : out pos_t);
end conv03;

architecture behav of conv03 is
begin
  o <= i;
  om <= im;
  ob <= ib;
  op <= ip;
end behav;
