#import "../../src/calculation.typ": *
#import "../../src/zi.typ"

#set page(width:auto, height: auto, margin:0.5em)

#let m = zi.m
#let s = zi.second


#let a1 = m[1+-0.9]
#let a2 = m[10+-0.4e1]
#let a3 = m[5]
#let s1 = s[55+-5]

#a1\
#a2\
#a3\
#s1\

#let add1 = add(a1, a2, round:(precision:1), exponent:"eng")
#display-method(add1) = #add1

#let add2 = add(m[55+-2e3], m[32+-2], exponent:"eng")
#display-method(add2) = #add2

// #add1.error-method = #add1.error-display
// #let add1 = quantity(11, "m", error:.16)


// #let value2 = div(add1, s1)
// #value2.method = #value2.display

// #value2.error-method = #value2.error-display

// #{
//   // value2.method = value2.display
// }

// #let value3 = pow(value2, div(a2, a3))

// #value3.method = #value3.display

// #value3.error-method = #value3.error-display







// #let a1 = quantity(1, "m", error:0.1)
// #let a2 = quantity(10, "m", error:0.2)
// #let a3 = quantity(5, "m")
// #let s1 = quantity(55, "s", error:5)

// #let add1 = add(a1, a2, round:(precision:2))
// #add1.method = #add1.display

// #add1.error-method = #add1.error-display
// #let add1 = quantity(11, "m", error:.16)


// #let value2 = div(add1, s1)
// #value2.method = #value2.display

// #value2.error-method = #value2.error-display

// #{
//   // value2.method = value2.display
// }

// #let value3 = pow(value2, div(a2, a3))

// #value3.method = #value3.display

// #value3.error-method = #value3.error-display