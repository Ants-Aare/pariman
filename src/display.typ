#let display-method(quantity, ..args)={
  let (data, trailing) = get-data(quantity)
  if data.source.op == "add"{
    display-add(data, ..args)
  }
}