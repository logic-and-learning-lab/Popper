%% From the paper: Céline Hocquette, Andrew Cropper: Relational Program Synthesis with Numerical Reasoning. AAAI 2023: 6425-6433
%% 10% of the examples are misclassified, i.e. have inverted positive/negative labels

%% a zendo structure must follow the rules:
%% zendo(V0):- piece(V0,V2),piece(V0,V1),green(V2),coord1(V1,V3),coord1(V2,V3),lhs(V1).
%% zendo(V0):- piece(V0,V2),red(V2),piece(V0,V3),green(V3),piece(V0,V1),blue(V1).


head_pred(zendo,1).
body_pred(piece,2).
body_pred(contact,2).
body_pred(coord1,2).
body_pred(coord2,2).
body_pred(size,2).
body_pred(blue,1).
body_pred(green,1).
body_pred(red,1).
body_pred(small,1).
body_pred(medium,1).
body_pred(large,1).
body_pred(upright,1).
body_pred(lhs,1).
body_pred(rhs,1).
body_pred(strange,1).

type(zendo,(state,)).
type(piece,(state,piece)).
type(contact,(piece,piece)).
type(coord1,(piece,real)).
type(coord2,(piece,real)).
type(size,(piece,real)).
type(blue,(piece,)).
type(green,(piece,)).
type(red,(piece,)).
type(small,(real,)).
type(medium,(real,)).
type(large,(real,)).
type(upright,(piece,)).
type(lhs,(piece,)).
type(rhs,(piece,)).
type(strange,(piece,)).

%% the state variable in the head is the only state variable allowed in a rule
unique_type(state).