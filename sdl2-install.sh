export old=$PWD
cd /tmp
ghcup install cabal latest
ghcup set cabal latest
wget https://www.libsdl.org/release/SDL2-2.32.10.tar.gz
tar -xzf SDL2-2.32.10.tar.gz
cd SDL2-2.32.10
./configure --prefix=$HOME/.local
make -j4
make install
export LD_LIBRARY_PATH=$HOME/.local/lib:$LD_LIBRARY_PATH
export PKG_CONFIG_PATH=$HOME/.local/lib/pkgconfig:$PKG_CONFIG_PATH
export PATH=$HOME/.local/bin:$PATH
cabal update
cabal install --lib sdl2
cd ..
wget https://github.com/libsdl-org/SDL_ttf/releases/download/release-2.24.0/SDL2_ttf-2.24.0.tar.gz
tar -xzf SDL2_ttf-2.24.0.tar.gz
cd SDL2_ttf-2.24.0
./configure --prefix=$HOME/.local
make -j4
make install
cabal update
cabal install --lib sdl2-ttf
cd $old