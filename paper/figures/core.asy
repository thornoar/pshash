size(12cm);
// settings.render = 16;
settings.outformat = "pdf";
defaultpen(fontsize(10pt));

usepackage("amsmath");
usepackage("amssymb");

struct node {
    pair pos;
    real rad1;
    real rad2;
    bool square;
    string label;

    void operator init (pair pos, real rad1, real rad2, bool square, string label) {
        this.pos = pos;
        this.rad1 = rad1;
        this.rad2 = rad2;
        this.square = square;
        this.label = label;
    }
}

real r1 = .5;
real r2 = .5;

real hs = 3, vs = 2;

node s_k = node((0,3*vs), r1, r2, false, "$\smash[b]{s_k}$");
node s_p = node((0,2*vs), r1, r2, false, "$\smash[b]{s_p}$");
node conf = node((0,1*vs), r1, r2, false, "$\mathfrak{L}$");

node conf_range = node((2*hs,1*vs), r1+.1, r2, false, "$\smash[b]{\#\mathfrak{L}}$");

node R_k = node((hs,3*vs), r1, r2, true, "$\smash[b]{R_k}$");
node R_p = node((hs,2*vs), r1, r2, true, "$\smash[b]{R_p}$");

node e = node((2*hs,2*vs), r1, r2, true, "$E$");

node mc = node((3*hs,.5*vs), r1+.2, r2, true, "$\mathcal{MC}$");

node res = node((4.5*hs, .5*vs), r1+1, r2+.15, false, "$\mathcal{H}(\mathfrak{L}, s_p, s_k)$");

void draw_node (node nd) {
    unravel nd;
    label(pos, Label(label));
    path p = square
        ? (shift(pos) * ((rad1, rad2) -- (-rad1,rad2) -- (-rad1, -rad2) -- (rad1, -rad2) -- cycle))
        : ellipse(pos, rad1, rad2);
    draw(p);
}

arrowbar head = Arrow(SimpleHead);

real mar = 0.1;

void drawarrow (node nd1, node nd2, bool ur = true, arrowbar head = head) {
    if (nd1.pos.y == nd2.pos.y) {
        draw((nd1.pos + (nd1.rad1, 0)) -- (nd2.pos - (nd2.rad1, 0)), arrow = head);
        return;
    }
    if (nd1.pos.x == nd2.pos.x) {
        draw((nd1.pos - (0, nd1.rad2)) -- (nd2.pos + (0, nd2.rad2)), arrow = head);
        return;
    }
    pair start = ur ? (nd1.pos + (nd1.rad1, 0)) : (nd1.pos - (0, nd1.rad2));
    pair midpoint = ur ? (nd2.pos.x, nd1.pos.y) : (nd1.pos.x, nd2.pos.y);
    pair mp1 = ur ? (midpoint - (mar, 0)) : (midpoint + (0, mar));
    pair mp2 = ur ? (midpoint - (0, mar)) : (midpoint + (mar, 0));
    pair dir1 = ur ? (1,0) : (0,-1);
    pair dir2 = ur ? (0,-1) : (1,0);
    pair finish = ur ? (nd2.pos + (0, nd2.rad2)) : (nd2.pos - (nd2.rad1, 0));

    draw(start -- mp1{dir1} .. {dir2}mp2 -- finish, arrow = head);
}

draw_node(s_k);
draw_node(s_p);
draw_node(conf);
draw_node(conf_range);
draw_node(res);

draw_node(R_k);
draw_node(R_p);
draw_node(e);
draw_node(mc);

drawarrow(conf, conf_range);

drawarrow(s_k, R_k);
drawarrow(s_p, R_p);
drawarrow(R_k, e);
drawarrow(R_p, e);
drawarrow(e, conf_range, head = BeginArrow(SimpleHead));

drawarrow(e, mc);
drawarrow(conf, mc, false);
drawarrow(mc, res);
