#let multiply-unit(units) = {
  units = units.filter(x=> x!= none)
  let units = units.map(x=> x.numerator) + units.filter(x=> x.denominator != ()).map(x=> 
    x.denominator.map(y=> {
      y.at(1) = "-" + y.at(1)
      y
    })
  )
  let sum = (:)
  for (unit, exponent) in units.join() {
    let found = sum.at(unit, default:none)
    if found == none {
      sum.insert(unit, int(exponent))
    } else {
      sum.at(unit) = sum.at(unit) + int(exponent)
    }
  }
  (numerator: sum.filter(x=> x > 0).map(x=> str(x)).pairs(), denominator: sum.filter(x=> x < 0).map(x=> str(-x)).pairs())
}

#let invert-unit(..units) = { units.pos().map(((n, e)) => (n, -e)) }

#let operate-unit(..units, func: it => it) = { units.pos().map(((n, e)) => (n, func(e))) }

#let power-unit(..units, n) = operate-unit(..units, func: e => n * e)

#let root-unit(..units, n) = operate-unit(..units, func: e => e / n)