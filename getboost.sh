BOOST_V=1_89_0
BOOST_DOT=1.89.0

#wget "https://boostorg.jfrog.io/artifactory/main/release/${BOOST_DOT}/source/boost_${BOOST_V}.tar.bz2" --no-check-certificate -O boost.tar.bz2
curl "https://archives.boost.io/release/${BOOST_DOT}/source/boost_${BOOST_V}.tar.bz2" --output boost.tar.bz2
tar xjf boost.tar.bz2
rm boost.tar.bz2
# remove any previous vendored tree, otherwise mv would nest the new one inside it
rm -rf src/lib/boost
mv boost_${BOOST_V}/ src/lib/boost/
