#!/bin/bash

# memoriam.sh: generate a `X-Clacks-Overhead` HTTP header nginx configuration line based on day-of-year & list of deceased.
# Author: Gwern Branwen
# Date: 2024-02-24
# When:  Time-stamp: "2026-12-17 19:08:19 gwern"
# License: CC-0
#
# memoriam.sh is intended for generating HTTP headers (<https://en.wikipedia.org/wiki/List_of_HTTP_header_fields>) which memorialize a dead person.
# (For other exotic HTTP headers seen in the wild, see <http://www.nextthing.org/archives/2005/08/07/fun-with-http-headers> <https://www.pingdom.com/blog/fun-and-unusual-http-response-headers/>.)
# It was based on a Terry Pratchett steampunk anecdote about optical telegraph signaling semaphore towers,
# and originally introduced to commemorate Terry Pratchett's death:
# <http://xclacksoverhead.org/home/about> <https://www.reddit.com/r/discworld/comments/2yt9j6/gnu_terry_pratchett/>
# <https://www.theguardian.com/books/shortcuts/2015/mar/17/terry-pratchetts-name-lives-on-in-the-clacks-with-hidden-web-code>
# <http://www.gnuterrypratchett.com/> <https://news.ycombinator.com/item?id=31348217>
#
# The traditional `X-Clacks-Overhead` is hardwired to "Terry Pratchett" (which also substantially simplifies implementation).
# I generalize it to multiple people, with the obvious choice of commemorating death-date (picking randomly for tiebreakers).
#
# For efficiency, the header is hardwired into a 1-line nginx configuration file, which is called from the main nginx configuration.
# (nginx doesn't seem to have a reasonable 'native' way to do it, and shelling out to an executable like a Perl would cost
# at least 50ms.) The nginx header looks like `add_header X-Clacks-Overhead "$AUTHOR";`, and the call is
# `include /etc/nginx/conf.d/memoriam.conf;`.
# The separate memorial configuration file is simply overwritten each day by a root cron job, and nginx config reloaded:
# `0 5 * * * rm /etc/nginx/conf.d/memoriam.conf ; /home/gwern/gwern.net/static/nginx/memoriam.sh > /etc/nginx/conf.d/memoriam.conf && systemctl reload nginx`.
#
# Thus, the header will change each day at 0 runtime cost while still being fairly straightforward to implement.
# The actual database/selection/overwriting is done by this Bash script.
# (Death-less days are handled automatically: the memorial configuration file is empty, and so the nginx inclusion simply does nothing, and no header is set.)
#
# Example:
# $ bash memoriam.sh
# add_header X-Clacks-Overhead "Claude Shannon";
#
# Requires: bash > 4.2.
#
# Default configuration is for Gwern Branwen, listing major influences on him.

set -euo pipefail

# Blacklist of previously considered candidates. Skip these in future searches.
# Vannevar Bush, Roald Dahl, Piet Hein, Ikkyū Sōjun, Donald Michie,
# Ryūtarō Nakamura, Friedrich Nietzsche, Robert Schlaifer, Cordwainer Smith (Paul Linebarger),
# John L. Kelly Jr., K. Anders Ericsson, Alice B. Sheldon, Samuel Johnson, Abraham Wald,
# Wisława Szymborska,
# Fujiwara no Shunzei, Lewis M. Terman, Philip Larkin, Chikamatsu Monzaemon,
# Samuel Butler, Thomas K. Landauer, William Empson, Isaac Newton, Leo Breiman,
# Arthur Schopenhauer, Robert L. Forward, Murray Leinster, C. S. Lewis, Fyodor Dostoevsky,
# Wakayama Bokusui, Frederick Mosteller, Paul Reps, Georges Bizet, Thomas Gray,
# Jacques Hadamard, Oliver Heaviside, Joseph Heller, Dōgen, W. S. Merwin,
# Henri Poincaré, Alexandre Dumas, Oliver Byrne, Erwin Schrödinger,
# William Rae Thompson, John D. C. Little, John C. Loehlin, Rudolf Koch,
# Edward L. Thorndike, Kenji Miyazawa, Edward Fredkin, John Brunner,
# Robert A. Heinlein, Joseph Needham, James R. Flynn, Charlie Munger,
# Stanisław Ulam, Leiji Matsumoto, Michael Crichton, Stanley Kubrick,
# Rudyard Kipling, Julian Jaynes, Robert C. Tryon, Yosa Buson, John Baskerville,
# Enrico Fermi, B. H. Liddell Hart, Margery Williams, Edward Seidensticker,
# Stephen Cole Kleene, Ronald Coase, George Orwell, Warren McCulloch, Eric Carle,
# Carl Sagan, Fred Hoyle, John B. Calhoun, Ernest Hemingway, Kobayashi Issa,
# Marcel Proust, Charles Spearman, Samuel Taylor Coleridge, Mark Twain,
# Alexander Luria, George Dantzig, Haskell Curry, Arthur C. Clarke, Joseph Conrad,
# Alexis de Tocqueville, George Pólya, Blaise Pascal, Edward Gorey, Ed White,
# Giacomo Puccini, Srinivasa Ramanujan, David Hilbert, Henry David Thoreau,
# Robert Louis Stevenson, Wolfgang Amadeus Mozart, Eugene Wigner,
# Edmund J. Sullivan, Bram Stoker, John Tenniel, Wallace Stevens, Daniel Keyes,
# John Crowley, Tsuchiya Kōitsu, Arnold Lobel, Ellen Raskin, Tomie dePaola,
# E. L. Konigsburg, F. Scott Fitzgerald, John Steakley, Akiyuki Nosaka,
# W. H. Auden, Pieter Bruegel the Elder, Delmore Schwartz, Ray Bradbury,
# Algernon Charles Swinburne, Edwin A. Abbott, Harlan Ellison, Takashi Yanase,
# E. B. White, Dante Alighieri, Simon Leys, W. S. Gilbert, Arthur Sullivan,
# Walt Whitman, Ella Cheever Thayer, Gabriel García Márquez, H. G. Wells,
# Takahama Kyoshi, Emily Dickinson, Keiko Nobumoto, Yoshifumi Kondō,
# Robert W. Chambers, Greg Bear, Frederik Pohl, Harry Harrison, Kurt Vonnegut,
# Alexander Pope, Alfred Tennyson, John le Carré, Miroslav Válek, Edith Wharton,
# Ludwig van Beethoven, Thomas Jefferson, Leonhard Euler, Seymour Cray,
# Giuseppe Tomasi di Lampedusa, Terry Goodkind,
# Jack Vance, Ruma Falk, Saigyō, Gian-Carlo Rota, Walter M. Miller Jr.,
# Mervyn Peake, John G. Kemeny, Benoît Mandelbrot, Philip Kapleau,
# Shel Silverstein, John Nash, Marcus Aurelius, William Saroyan,
# Shiing-Shen Chern, T. H. White, L. M. Montgomery, Vladimir Nabokov,
# Robert M. Pirsig, Hope Mirrlees, Donald J. Sobol, Lord Dunsany,
# Margaret Wise Brown, Katsushika Hokusai, Ronald Graham, Peter Medawar,
# Morris Kline, Harold Bloom, Aleister Crowley, Hugh Lofting, E. Nesbit,
# Frances Hodgson Burnett, Louise Fitzhugh, Lynne Reid Banks, Wilson Rawls,
# William Morris, Imre Lakatos, Frank Benford, Glenn W. Brier, Herman Rubin,
# George E. P. Box, J. E. Littlewood, Theodosius Dobzhansky, Matthew Arnold,
# Walter Scott, Robert Anton Wilson, James Blish, Rick Cook, Hal Clement,
# Mikhail Bulgakov, Hermann Hesse, Aldous Huxley, Albert Camus, Samuel Beckett,
# Cormac McCarthy, Snorri Sturluson, Charles G. Finney, Philip José Farmer,
# Yevgeny Zamyatin, Peter Drucker, Ralph Waldo Emerson, Carl Friedrich Gauss,
# Jerzy Neyman, Grace Hopper, Frédéric Bastiat, J. G. Ballard,
# Niccolò Machiavelli, Hervey Cleckley, George Bernard Shaw,
# John F. Shepard, Michael S. Hart, Emperor Go-Toba, Laveen N. Kanal,
# William Weaver, David R. Cox, Takeo Chii, Benjamin Gompertz, Boris Karloff,
# Joe Armstrong, Douglas Lenat, Adolfo Bioy Casares, Pierre de Fermat,
# Edward C. Tolman, Christopher Tolkien, Kentarō Miura, Woody Bledsoe,
# René Girard, Cosimo de’ Medici, Alec Guinness, Chuck Jones,
# Siméon Denis Poisson, Andrei Tarkovsky, Henry Darger, Michiyo Yasuda,
# Shūhei Fujisawa, Debbie Reynolds, David Wright, Richard Williams,
# Graham Chapman

# Define an associative array with MM-DD as keys and names separated by ", " as values
declare -A memorials=(
    ["01-01"]="Niklaus Wirth"
    ["01-02"]="Derek Parfit"
    ["01-04"]="T. S. Eliot"
    ["01-06"]="George R. Price"
    ["01-07"]="Richard Hamming"
    ["01-08"]="Robert Baden-Powell"
    ["01-11"]="Aaron Swartz"
    ["01-13"]="Scott Adams"
    ["01-14"]="Kurt Gödel, Lewis Carroll"
    ["01-16"]="John C. Bogle"
    ["01-17"]="Francis Galton"
    ["01-19"]="Frank Ramsey"
    ["01-21"]="Terry Jones"
    ["01-22"]="Ursula K. Le Guin"
    ["01-24"]="Marvin Minsky"
    ["01-28"]="W. B. Yeats"
    ["01-29"]="Robert Frost"
    ["01-31"]="A. A. Milne"
    ["02-02"]="Bertrand Russell"
    ["02-04"]="James Reason"
    ["02-05"]="Brian Jacques"
    ["02-06"]="Raymond Smullyan"
    ["02-07"]="Alan Perlis"
    ["02-08"]="John von Neumann"
    ["02-09"]="Herbert A. Simon"
    ["02-10"]="Laura Ingalls Wilder"
    ["02-11"]="Frank Herbert"
    ["02-13"]="Richard Wagner"
    ["02-14"]="Julian Huxley, Paul Meehl"
    ["02-15"]="Richard Feynman"
    ["02-19"]="Umberto Eco, Deng Xiaoping"
    ["02-21"]="Baruch Spinoza, Dan Simmons"
    ["02-23"]="John Keats"
    ["02-24"]="Claude Shannon, Donald Keene"
    ["02-26"]="Hermann Ebbinghaus"
    ["02-28"]="Freeman Dyson"
    ["02-29"]="Robert H. Brower"
    ["03-03"]="Sewall Wright"
    ["03-04"]="Gary Gygax"
    ["03-07"]="W. D. Hamilton"
    ["03-13"]="David Rumelhart"
    ["03-15"]="H. P. Lovecraft"
    ["03-17"]="Christopher Alexander, François de La Rochefoucauld"
    ["03-18"]="R. A. Lafferty, Norbert Wiener, Harold Jeffreys"
    ["03-19"]="Richard Bellman, Chuck Norris"
    ["03-20"]="Vernor Vinge, Philip K. Dick"
    ["03-22"]="Mark Lombardi"
    ["03-23"]="Pierre-Simon Laplace"
    ["03-24"]="Gordon Moore, Jules Verne"
    ["03-27"]="Stanisław Lem, Daniel Kahneman, M. C. Escher"
    ["03-28"]="John L. Young"
    ["04-05"]="I. J. Good, Isao Takahata"
    ["04-06"]="Isaac Asimov"
    ["04-07"]="Thomas Bayes"
    ["04-09"]="Francis Bacon"
    ["04-11"]="John Conway"
    ["04-14"]="Gene Wolfe"
    ["04-17"]="Benjamin Franklin"
    ["04-19"]="Charles Darwin, Daniel Dennett, Damien Broderick"
    ["04-23"]="William Shakespeare"
    ["04-25"]="George Herriman"
    ["04-26"]="Seth Roberts"
    ["04-27"]="Karl Pearson"
    ["03-12"]="Terry Pratchett"
    ["04-29"]="Ludwig Wittgenstein, C. P. Cavafy"
    ["04-30"]="E. T. Jaynes, A. E. Housman"
    ["05-05"]="Ritsuko Okazaki"
    ["05-06"]="Donald T. Campbell, L. Frank Baum"
    ["05-07"]="John Stuart Mill"
    ["05-08"]="Maurice Sendak"
    # Yunmen Wenyan died between 11 PM on May 10 and 1 AM on May 11, 949 (Urs App, Zen Master Yunmen).
    ["05-10"]="Yunmen Wenyan"
    ["05-11"]="Douglas Adams, Frederic W. Goudy"
    ["05-14"]="Walter Pitts"
    ["05-19"]="Stanislav Petrov"
    ["05-22"]="Martin Gardner, Robert Asprin"
    ["05-28"]="Phil Hartman"
    ["05-29"]="Anne Roe"
    ["06-02"]="Alexander Shulgin, Amos Tversky"
    ["06-03"]="Franz Kafka"
    ["06-07"]="Alan Turing"
    # Shōtetsu died on 長禄3年5月9日 (1459-06-09 Julian). See /doc/japan/poetry/shotetsu/2005-shino.pdf#page=44
    ["06-09"]="Iain M. Banks, Shōtetsu"
    ["06-13"]="Miyamoto Musashi"
    ["06-14"]="Jorge Luis Borges, G. K. Chesterton, Edward FitzGerald, Roger Zelazny"
    ["06-16"]="Daniel Ellsberg"
    ["06-26"]="John E. Hunter"
    ["07-01"]="R. Buckminster Fuller"
    ["07-02"]="Douglas Engelbart"
    ["07-06"]="Kenneth Grahame"
    ["07-07"]="Arthur Conan Doyle"
    ["07-08"]="Howard Raiffa, David Blackwell"
    ["07-11"]="Frank Rosenblatt"
    ["07-19"]="James C. Scott"
    ["07-20"]="Bruno de Finetti, Neil Armstrong"
    ["07-23"]="Robert Ettinger"
    ["07-26"]="John Tukey, Winsor McCay"
    ["07-29"]="R. A. Fisher"
    ["07-31"]="Antoine de Saint-Exupéry"
    ["08-06"]="Edsger W. Dijkstra"
    ["08-11"]="Robin Williams"
    ["08-12"]="Julian C. Stanley, William Blake"
    ["08-21"]="Frank L. Schmidt"
    ["08-24"]="Satoshi Kon"
    ["08-25"]="David Hume"
    ["08-26"]="William James"
    ["08-28"]="Hal Finney"
    ["08-30"]="Seamus Heaney, Mikhail Gorbachev"
    ["09-06"]="Olaf Stapledon"
    ["09-12"]="Norman Borlaug, David Foster Wallace"
    ["09-16"]="Robert Jordan"
    ["09-19"]="Italo Calvino"
    ["09-20"]="J. R. R. Tolkien"
    ["09-24"]="Dr. Seuss"
    ["09-25"]="James P. Carse"
    ["09-26"]="Fujiwara no Teika"
    ["09-28"]="J. Scott Armstrong"
    ["09-30"]="Alfred Bester"
    ["10-01"]="Robert Bakewell"
    ["10-07"]="Peter H. Rossi, Edgar Allan Poe"
    ["10-12"]="Dennis Ritchie, Utagawa Hiroshige"
    ["10-16"]="William Sealy Gosset"
    ["10-19"]="Jonathan Swift, Thomas Browne"
    ["10-20"]="Andrey Kolmogorov, Richard Francis Burton"
    ["10-22"]="Arthur Jensen"
    ["10-24"]="John McCarthy"
    ["11-01"]="L. J. Savage, Yehuda Yudkowsky"
    # Westminster Abbey dates Milton’s death to November 8, 1674. Campbell & Corns give the night of November 9–10.
    ["11-08"]="John Milton"
    ["11-10"]="Richard A. Posner"
    ["11-17"]="Fred Brooks"
    ["11-28"]="Matsuo Bashō"
    ["11-29"]="Tom Stoppard"
    ["11-30"]="Oscar Wilde"
    ["12-01"]="Warren Buffett, J. B. S. Haldane"
    # MacTutor gives 1131-12-04 for Omar Khayyám. Encyclopaedia Iranica notes that even the year is uncertain.
    ["12-04"]="Omar Khayyám"
    ["12-07"]="Ray Solomonoff"
    ["12-13"]="Thomas Schelling, Timothy C. May"
    ["12-22"]="Beatrix Potter"
    ["12-26"]="Charles Babbage"
    ["12-28"]="Ian Murdock"
)
# Validate configuration data: Check for unique values and key-value pairs
declare -A value_check=()
for key in "${!memorials[@]}"; do
    value="${memorials[$key]}"
    # Check for unique value
    if [[ -n "${value_check[$value]:-}" ]]; then
        echo "Duplicate value found: $value" >&2
        exit 1
    else
        value_check["$value"]=1
    fi
done

today=$(TZ="America/New_York" date +%m-%d)

# Function to pick a random name from a list separated by ", "
pick_random_name() {
    local NAMES
    # Replace ", " with newline; this assumes ", " does not appear within names themselves
    local names_string="${1//, /$'\n'}"
    # Read names into an array, splitting on newline
    mapfile -t NAMES <<< "$names_string"
    # Pick a random name from the array
    echo "${NAMES[$RANDOM % ${#NAMES[@]}]}"
}
# Check if today's date has an entry in the memorials
if [[ -v memorials[$today] ]]; then
    # If today's date has multiple names, pick one at random:
    author=$(pick_random_name "${memorials[$today]}")
    echo "add_header X-Clacks-Overhead \"$author\";"
fi
