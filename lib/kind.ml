type 'kind t = { name : string; id : 'kind Type.Id.t }

let make name = { name; id = Type.Id.make () }
let sub kind name = { name = kind.name ^ "." ^ name; id = kind.id }
let name kind = kind.name
let same first second = Type.Id.provably_equal first.id second.id
