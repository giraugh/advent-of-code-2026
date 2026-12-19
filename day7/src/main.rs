use std::{
    collections::{HashMap, HashSet},
    error::Error,
    fmt::Debug,
    io::{Read, stdin},
    ops::{self},
};

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
struct Loc {
    x: isize,
    y: isize,
}

impl Debug for Loc {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.x)?;
        write!(f, ",")?;
        write!(f, "{}", self.y)?;
        Ok(())
    }
}

impl ops::Add for Loc {
    type Output = Loc;

    fn add(self, rhs: Self) -> Self::Output {
        Self {
            x: self.x + rhs.x,
            y: self.y + rhs.y,
        }
    }
}

impl ops::Sub for Loc {
    type Output = Loc;

    fn sub(self, rhs: Self) -> Self::Output {
        Self {
            x: self.x - rhs.x,
            y: self.y - rhs.y,
        }
    }
}

impl Loc {
    fn parse(input: &str) -> Result<Self, String> {
        let (x, y) = input.split_once(",").ok_or("No delim")?;
        Ok(Self {
            x: x.parse().map_err(|_| "Invalid int")?,
            y: y.parse().map_err(|_| "Invalid int")?,
        })
    }

    fn between(a: Self, b: Self) -> Self {
        Self {
            x: (a.x + b.x) / 2,
            y: (a.y + b.y) / 2,
        }
    }

    fn invert(&self) -> Self {
        Self {
            x: -self.x,
            y: -self.y,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
enum LocInstr {
    At(Loc),
    From {
        delta: Loc,
        from: String,
    },
    // Exactly in the middle of a and b
    Between {
        a: String,
        b: String,
    },
    /// Inverse of between, find an edge from the middle and the other edge
    IBetween {
        middle: String,
        other: String,
    },
}

impl LocInstr {
    /// Parse an "is ..." prefixed instr string
    fn parse(input: &str) -> Result<Self, String> {
        if let Some(s) = input.strip_prefix("is at ") {
            return Ok(Self::At(Loc::parse(s)?));
        }

        if let Some(s) = input.strip_prefix("is between ") {
            let (a, b) = s.split_once(" and ").ok_or("Missing and delim")?;
            let (a, b) = (a.into(), b.into());
            return Ok(Self::Between { a, b });
        }

        if let Some(s) = input.strip_prefix("is ") {
            let (delta, from) = s.split_once(" from ").ok_or("No from delim")?;
            let delta = Loc::parse(delta)?;
            return Ok(Self::From {
                delta,
                from: from.into(),
            });
        }

        Err(format!("Invalid location instruction {input:?}"))?
    }
}

#[derive(Debug, Clone)]
struct InstrSet {
    /// Hashmap from location to how to produce that location
    productions: HashMap<String, Vec<LocInstr>>,

    /// Known locations memoize cache
    locations: HashMap<String, Loc>,

    /// a history of nodes so we can
    history: Vec<String>,
}

impl InstrSet {
    fn parse(input: &str) -> Result<Self, String> {
        let productions = input
            .trim()
            .lines()
            .map(|l| {
                let (name, rest) = l.split_once(" ").ok_or("Missing whitespace delim")?;
                Ok((name.to_owned(), LocInstr::parse(rest)?))
            })
            .collect::<Result<Vec<(String, LocInstr)>, String>>()?;
        Ok(Self::new(productions))
    }

    fn new(ps: Vec<(String, LocInstr)>) -> Self {
        let mut productions = HashMap::<String, Vec<LocInstr>>::new();
        let mut locations = HashMap::new();
        for (k, p) in ps {
            match p.clone() {
                LocInstr::At(loc) => {
                    locations.insert(k, loc);
                }
                _ => {
                    productions.entry(k.clone()).or_default().push(p);
                }
            };
        }

        Self {
            locations,
            productions,
            history: Vec::new(),
        }
    }

    /// Go and replace all instances of A with B
    /// and remove any production rules for A
    fn replace(&mut self, from: &str, to: &str) {
        // Do the replace the other way if the location has special meaning
        if from == "X" || from == "SHOVEL" {
            return self.replace(to, from);
        }

        for ps in self.productions.values_mut() {
            *ps = ps
                .clone()
                .into_iter()
                .map(|p| match p {
                    ref ins @ LocInstr::At(_) => ins.clone(),
                    ref ins @ LocInstr::From { delta, from: ref f } => {
                        if f == from {
                            LocInstr::From {
                                delta,
                                from: to.into(),
                            }
                        } else {
                            ins.clone()
                        }
                    }
                    ref ins @ LocInstr::Between { ref a, ref b } => {
                        if a == from {
                            LocInstr::Between {
                                a: to.into(),
                                b: b.into(),
                            }
                        } else if b == from {
                            LocInstr::Between {
                                a: a.into(),
                                b: to.into(),
                            }
                        } else {
                            ins.clone()
                        }
                    }
                    ref ins @ LocInstr::IBetween {
                        ref middle,
                        ref other,
                    } => {
                        if middle == from {
                            LocInstr::IBetween {
                                middle: to.into(),
                                other: other.into(),
                            }
                        } else if other == from {
                            LocInstr::IBetween {
                                middle: middle.into(),
                                other: to.into(),
                            }
                        } else {
                            ins.clone()
                        }
                    }
                })
                .collect();
        }

        // and remove that entry entirely
        self.productions.remove(from);
    }

    fn add_production(&mut self, k: &str, p: LocInstr) {
        if let LocInstr::At(loc) = p {
            self.locations.insert(k.to_owned(), loc);
        } else {
            self.productions.entry(k.to_owned()).or_default().push(p);
        }
    }

    /// Adjust the productions to add more entries / do rewrites
    /// in particular:
    ///  1. P+o = A -> P = A-o
    ///  2. Between(A, P, B) -> A=P+(P-B), B=P+(P-A)
    fn add_symm(&mut self) {
        // case 1
        for (k, ps) in self.productions.clone().iter() {
            for p in ps {
                if let LocInstr::From { delta, from } = p {
                    self.add_production(
                        from,
                        LocInstr::From {
                            from: k.clone(),
                            delta: delta.invert(),
                        },
                    );
                }
            }
        }

        // case 2
        for (k, ps) in self.productions.clone().iter() {
            for p in ps {
                if let LocInstr::Between { a, b } = p {
                    self.add_production(
                        b,
                        LocInstr::IBetween {
                            middle: k.into(),
                            other: a.into(),
                        },
                    );
                    self.add_production(
                        a,
                        LocInstr::IBetween {
                            middle: k.into(),
                            other: b.into(),
                        },
                    );
                }
            }
        }

        // 5.
        // consider each pair of between productions
        let between_prods = self
            .production_entries()
            .filter(|(_, p)| matches!(p, LocInstr::Between { .. }))
            .collect::<Vec<_>>();
        for i in 0..between_prods.len() {
            for j in i + 1..between_prods.len() {
                let (
                    (k1, LocInstr::Between { a: a1, b: b1 }),
                    (k2, LocInstr::Between { a: a2, b: b2 }),
                ) = (&between_prods[i], &between_prods[j])
                else {
                    unreachable!();
                };

                // case 5: the bounds are all different but seperated by the same delta
                // for this, we need to know if there is a "From" rule for the bounds
                // at this point, we have changed the from productions so that they are symmetrical
                // so we can just check one side
                if a1 != a2 && b1 != b2 && a1 != b1 && a2 != b2 && k1 != k2 {
                    let from_a1 = self.production_entries().find_map(|(k, p)| {
                        if let LocInstr::From { delta, from } = p {
                            if from == *a1 && k == *a2 {
                                Some(delta)
                            } else {
                                None
                            }
                        } else {
                            None
                        }
                    });
                    let from_b1 = self.production_entries().find_map(|(k, p)| {
                        if let LocInstr::From { delta, from } = p {
                            if from == *b1 && k == *b2 {
                                Some(delta)
                            } else {
                                None
                            }
                        } else {
                            None
                        }
                    });
                    if let (Some(from_a1), Some(from_b1)) = (from_a1, from_b1)
                        && from_a1 == from_b1
                    {
                        // then, k1 and k2 use this same offset
                        self.add_production(
                            k2,
                            LocInstr::From {
                                delta: from_a1,
                                from: k1.into(),
                            },
                        );
                        self.add_production(
                            k1,
                            LocInstr::From {
                                delta: from_a1.invert(), // I THINK?
                                from: k2.into(),
                            },
                        );
                    }
                }
            }
        }
    }

    ///  3. Between(A1, P1, B1) ^ Between(A1, P2, B1) -> P1 = P2
    ///  4. Between(A1, P1, B1) ^ Between(A2, P1, B1) -> A1 = A2
    ///  5. Between(A1, P1, B1) ^ Between(A2, P2, B2) ^ (A2=A1+o) ^ (B2=B1+o) -> P1 = P2 + o
    fn rewrite(&mut self) {
        // consider each pair of between productions
        let between_prods = self
            .production_entries()
            .filter(|(_, p)| matches!(p, LocInstr::Between { .. }))
            .collect::<Vec<_>>();
        for i in 0..between_prods.len() {
            for j in i + 1..between_prods.len() {
                let (
                    (k1, LocInstr::Between { a: a1, b: b1 }),
                    (k2, LocInstr::Between { a: a2, b: b2 }),
                ) = (&between_prods[i], &between_prods[j])
                else {
                    unreachable!();
                };

                // case 3: the bounds are the same
                if a1 == a2 && b1 == b2 && k1 != k2 {
                    // then k1 is k2
                    self.replace(k1, k2);
                    break;
                }

                // case 4: all but one sides bound are the same
                if a1 != a2 && b1 == b2 && k1 == k2 {
                    self.replace(a1, a2);
                    break;
                }
                if b1 != b2 && a1 == a2 && k1 == k2 {
                    self.replace(b1, b2);
                    break;
                }
            }
        }
    }

    fn dedupe(&mut self) {
        for ps in self.productions.values_mut() {
            *ps = ps
                .clone()
                .into_iter()
                .collect::<HashSet<_>>()
                .into_iter()
                .collect::<Vec<_>>()
        }
    }

    fn production_entries(&self) -> impl Iterator<Item = (String, LocInstr)> {
        self.productions
            .iter()
            .flat_map(|(k, ps)| ps.iter().map(move |p| (k.to_owned(), p.clone())))
    }

    fn resolve(&mut self, location: &str) -> Option<Loc> {
        eprintln!("{}check for {location}", " ".repeat(self.history.len()));
        // Do we already know it?
        let known = self.loc_of(location);
        if known.is_some() {
            return known;
        }

        // Okay so we are going to attempt to resolve it
        // but first, is this a cycle?
        if self.history.contains(&location.to_owned()) {
            return None;
        }

        // Add to history, attempt to resolve then pop from history once done
        self.history.push(location.to_owned());
        let result = self.resolve_(location);
        if let Some(l) = result {
            eprintln!(
                "{}found {} at {:?}",
                " ".repeat(self.history.len()),
                location,
                l
            );
            self.locations.insert(location.to_owned(), l);
        }
        self.history.pop();
        result
    }

    /// Attempt to resolve backwards from the target location
    fn resolve_(&mut self, location: &str) -> Option<Loc> {
        // then, is it the left hand of a production that we know all the "ingredients" for?
        let mut prods_for = self.productions.get(location)?.clone();
        prods_for.sort_unstable_by_key(|p| {
            if matches!(p, LocInstr::From { .. }) {
                0
            } else {
                1
            }
        });
        let produced = prods_for.iter().find_map(|p| match p {
            LocInstr::At(_) => unreachable!(),
            LocInstr::From { delta, from } => self.resolve(from).map(|from| from + *delta),
            LocInstr::Between { a, b } => {
                if let (Some(a), Some(b)) = (self.resolve(a), self.resolve(b)) {
                    Some(Loc::between(a, b))
                } else {
                    None
                }
            }
            LocInstr::IBetween { middle, other } => {
                if let (Some(middle), Some(other)) = (self.resolve(middle), self.resolve(other)) {
                    Some(middle - (other - middle))
                } else {
                    None
                }
            }
        });
        if produced.is_some() {
            return produced;
        }

        None
    }

    fn loc_of(&self, location: &str) -> Option<Loc> {
        self.locations.get(location).cloned()
    }
}

fn main() -> Result<(), Box<dyn Error>> {
    let mut s = String::new();
    stdin().read_to_string(&mut s)?;

    // Parse input
    let mut instrs = InstrSet::parse(&s)?;

    // Find the shovel
    // let shovel_loc = instrs.resolve("SHOVEL");
    // println!("P1={:?}", shovel_loc.expect("Could not find shovel"));

    // then do some rule rewriting to make use of symmetries
    instrs.add_symm();
    instrs.dedupe();
    loop {
        let a = instrs.productions.len();
        instrs.rewrite();
        let b = instrs.productions.len();
        if a == b {
            break;
        }
    }
    instrs.add_symm();
    instrs.dedupe();
    dbg!(&instrs.productions);

    // Then try to find X
    let x_loc = instrs.resolve("X");
    println!("P2={:?}", x_loc.expect("Could not find X"));

    Ok(())
}
