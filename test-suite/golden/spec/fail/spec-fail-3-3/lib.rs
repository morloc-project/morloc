pub struct Temp {
    pub c: i64,
}

pub fn mk_temp(c: i64) -> Temp {
    Temp { c }
}

pub fn temps(c: i64) -> Vec<Temp> {
    vec![Temp { c: 1 }, Temp { c }]
}

pub fn strict(c: i64) -> Temp {
    from_plain(c)
}

pub fn degrees(t: &Temp) -> i64 {
    t.c
}

pub fn from_plain(c: i64) -> Temp {
    if c < 0 {
        panic!("too cold")
    }
    Temp { c }
}

pub fn to_plain(t: &Temp) -> i64 {
    if t.c < 0 {
        panic!("too cold")
    }
    t.c
}

pub fn pair_one(c: i64) -> (String, Option<Temp>) {
    ("a".to_string(), Some(Temp { c }))
}

pub fn pairs(c: i64) -> Vec<(String, Temp)> {
    vec![("a".to_string(), Temp { c }), ("b".to_string(), Temp { c: 2 })]
}
