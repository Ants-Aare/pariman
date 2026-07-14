#import "../converter.typ"
#import "../utils.typ":get-data, info-to-float, info-to-error
#import "@preview/zero:0.6.1"
#import "@preview/elembic:1.1.1" as e

#let display-add(data, ..args)={
  let summands = data.source.data
  for i in range(0, summands.len()){
    let summand = summands.at(i)
    if i != 0{
      sym.space.thin
      $+$
      sym.space.thin
    }
    zero.zi.units.qty(summand.value, summand.unit, ..args)
  }
}
#let display-add-error(quantities)={
    conv.rss-method(..quantities.map(x => x.error-method))
}

#let add(
  ..quantities,
) = {
  let (data, trailing) = get-data(quantities.pos())
  assert(
    data.all(x => x.unit == data.first().unit),
    message: "All parameters must have the same unit.",
  )
  
  let sum = data.map(x=>info-to-float(x.info)).sum()
  let error = converter.rss(data.map(x => info-to-error(x.info)))

  let e = int.max
  for x in data{
    let e-value = if x.info.e != none{int(x.info.e)} else{0}
    if e-value < e{
      e = e-value
    }
  }
  if e == int.max or e == 0{
    e = none
  }
  if e != none{
    let multiplier = float("1e" + str(e))
    sum = sum / multiplier
    if error != none{
      error = error / multiplier
    }
  }
  let value = str(sum)
  if error != none{
    let (before, after) = (0, 0)
    for x in data{
      let (b, a) = (x.info.pm.at(0).len(), x.info.pm.at(1).len())
      if b > before{
        before = b
      }
      if a > after{
        after = a
      }
    }
     value += "+-" + str(error).slice(0, (before + 1 + after))
  }
  if e != none{
    value += "e" + str(e)
  }

  let result = (
    value:value,
    info: zero.impl.parsing.parse-numeral(value),
    unit:data.first().unit,
    error:error,
    source:(
      op:"add",
      data:data,
    )
  )
  let args = arguments(..trailing, ..quantities.named())
  metadata(result)
  zero.zi.units.qty(value, result.unit, ..args)

  // _make-quantity(
  //   value: result,
  //   unit: units.at(0),
  //   places: new-places,
  //   round-mode: "places",
  //   display: display,
  //   display-error: display-error,
  //   error-method: error-method(qnts),
  //   source: "add",
  //   ..formatting,
  // )
}