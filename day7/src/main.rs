use std::{
    collections::HashMap,
    error::Error,
    fmt::Debug,
    io::{Read, stdin},
    iter::empty,
    ops::{self},
};

#[derive(Clone, Copy)]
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

#[derive(Debug, Clone)]
enum LocInstr {
    At(Loc),
    From { delta: Loc, from: String },
    Between { a: String, b: String },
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
    /// All productions, tagged with the relevant production
    /// i.e LOCATION produced by RECIPE
    /// location is non-unique
    /// @warning append-only so indices dont break
    productions: Vec<(String, LocInstr)>,

    /// Index for locations
    /// maps a location name to a list of relevant production indices
    /// that *use* that location (not that result in it, i.e not the key)
    index: HashMap<String, Vec<usize>>,

    /// Known locations
    locations: HashMap<String, Loc>,

    /// History when recursing (for cycle prevention)
    history: Vec<String>,
}

impl InstrSet {
    fn new(ps: Vec<(String, LocInstr)>) -> Self {
        let mut productions = Vec::new();
        let mut index = HashMap::<String, Vec<usize>>::new();
        let mut locations = HashMap::new();
        for (k, p) in ps {
            match p.clone() {
                LocInstr::At(loc) => {
                    locations.insert(k, loc);
                }
                LocInstr::From { from: f, .. } => {
                    productions.push((k.clone(), p));
                    index
                        .entry(f.clone())
                        .or_default()
                        .push(productions.len() - 1);
                }
                LocInstr::Between { a, b } => {
                    productions.push((k.clone(), p));
                    index
                        .entry(a.clone())
                        .or_default()
                        .push(productions.len() - 1);
                    index
                        .entry(b.clone())
                        .or_default()
                        .push(productions.len() - 1);
                }
            };
        }

        Self {
            index,
            locations,
            productions,
            history: Vec::new(),
        }
    }

    fn resolve(&mut self, location: &str) -> Option<Loc> {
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
        let prods_for = self.productions_for(location.into()).collect::<Vec<_>>();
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
        });
        if produced.is_some() {
            return produced;
        }

        // Otherwise we'd have to do something tricky...
        // pull in productions which use the target location and re-frame them to see if possible
        let prods_using = self.productions_using(location).collect::<Vec<_>>();
        let produced = prods_using.iter().find_map(|(k, p)| {
            // for all of these, we can proceed only if we know `k`
            let k_loc = self.resolve(k)?;
            match p {
                LocInstr::At(_) => unreachable!(),
                LocInstr::From { delta, from } => {
                    assert_eq!(from, location);
                    // we can invert this so that we find `from` by moving `-delta` from `k` instead
                    Some(delta.invert() + k_loc)
                }
                LocInstr::Between { a, b } => {
                    // so we will know one of a or b and the other will be the one we care about
                    let need_to_know = if location == a { b } else { a };
                    self.resolve(need_to_know).map(|known_loc| {
                        // so k_loc is between known_loc and our target_loc
                        // so therefore the distance to k_loc from known_loc is the same as to our target_loc from k_loc
                        let to_known = k_loc - known_loc;
                        k_loc + to_known.invert()
                    })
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

    /// innefficient but not hard to improve if it works in practice
    fn productions_for(&self, location: String) -> impl Iterator<Item = LocInstr> {
        self.productions
            .iter()
            .filter(move |&(k, _)| k == &location)
            .map(|(_, p)| p)
            .cloned()
    }

    fn productions_using(
        &self,
        location: &str,
    ) -> Box<dyn Iterator<Item = (String, LocInstr)> + '_> {
        let Some(indices) = self.index.get(location) else {
            return Box::new(empty());
        };

        Box::new(indices.iter().map(|i| self.productions[*i].clone()))
    }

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
}

fn main() -> Result<(), Box<dyn Error>> {
    let mut s = String::new();
    stdin().read_to_string(&mut s)?;

    // Parse input
    let mut instrs = InstrSet::parse(&s)?;

    // Find the shovel
    let shovel_loc = instrs.resolve("SHOVEL");
    println!("P1={:?}", shovel_loc.expect("Could not find shovel"));

    // Then hard mode, find X
    let x_loc = instrs.resolve("X");
    println!("P2={:?}", x_loc.expect("Could not find X"));

    Ok(())
}
