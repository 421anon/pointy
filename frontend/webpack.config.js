const path = require("path");
const os = require("os");
const HtmlWebpackPlugin = require("html-webpack-plugin");
const nodeModulePaths = (process.env.NODE_PATH || "node_modules").split(":").filter(Boolean);
const backendTarget = process.env.PROXY_TARGET || "http://localhost:8080";
// The instance's tokenAuth.loginUrl; when set, the dev server stands in for its token gate.
const loginUrl = process.env.POINTY_LOGIN_URL;
const loginSeparator = !loginUrl?.includes("?") ? "?" : /[?&]$/.test(loginUrl) ? "" : "&";

// The instance's session cookie is Secure; drop that so it is kept over plain HTTP.
function devSessionCookie(proxyRes) {
  const cookies = proxyRes.headers["set-cookie"];
  if (cookies) proxyRes.headers["set-cookie"] = cookies.map((cookie) => cookie.replace(/;\s*Secure/i, ""));
}

// Like the instance's nginx: page loads without a session go to the login page.
// Browsers send no Sec-Fetch-* headers to plain-HTTP hosts, so detect page loads by Accept.
function loginRedirect(req, res, next) {
  const navigation = req.method === "GET" && (req.headers.accept || "").includes("text/html");
  if (!navigation || /(^|;\s*)pointy-session=/.test(req.headers.cookie || "")) {
    next();
    return;
  }
  res.writeHead(302, { Location: `${loginUrl}${loginSeparator}redirect=${req.url}` });
  res.end();
}

module.exports = {
  entry: "./index.js",
  output: {
    filename: "bundle.[contenthash].js",
    path: path.resolve(__dirname, "dist"),
    publicPath: "/",
    clean: true,
  },
  module: {
    rules: [
      {
        test: /\.elm$/,
        exclude: [/elm-stuff/, /node_modules/],
        use: {
          loader: "elm-webpack-loader",
          options: {
            optimize: process.env.NODE_ENV === "production",
            debug: false,
          },
        },
      },
      {
        test: /\.s[ac]ss$/i,
        resourceQuery: /lazy/,
        use: [
          {
            loader: "style-loader",
            options: { injectType: "lazyStyleTag" },
          },
          "css-loader",
          "sass-loader",
        ],
      },
      {
        test: /\.s[ac]ss$/i,
        resourceQuery: { not: [/lazy/] },
        use: ["style-loader", "css-loader", "sass-loader"],
      },
      {
        test: /\.css$/i,
        use: ["style-loader", "css-loader"],
      },
      {
        test: /\.(png|jpe?g|gif|svg|woff2)$/i,
        type: "asset/resource",
      },
    ],
  },
  plugins: [
    new HtmlWebpackPlugin({
      template: "index.html",
      inject: "body",
    }),
  ],
  performance: {
    maxAssetSize: 6 * 1024 * 1024,
    maxEntrypointSize: 2 * 1024 * 1024,
  },
  devServer: {
    static: {
      directory: path.join(__dirname, "dist"),
    },
    compress: false,
    allowedHosts: [os.hostname()],
    port: 3000,
    hot: true,
    liveReload: true,
    historyApiFallback: true,
    proxy: [
      {
        context: ["/backend"],
        target: backendTarget,
        changeOrigin: true,
        pathRewrite: { "^/backend": "" },
        // Missing over plain HTTP; without it the token gate answers 401s with a login redirect.
        headers: { "Sec-Fetch-Mode": "cors" },
      },
      ...(loginUrl
        ? [
            {
              context: ["/token-login", "/token-logout"],
              target: new URL(backendTarget).origin,
              changeOrigin: true,
              onProxyRes: devSessionCookie,
            },
          ]
        : []),
    ],
    setupMiddlewares: (middlewares) =>
      loginUrl ? [{ name: "login-redirect", middleware: loginRedirect }, ...middlewares] : middlewares,
  },

  resolve: {
    modules: nodeModulePaths,
    fallback: { path: false, fs: false, crypto: false },
  },

  resolveLoader: {
    modules: nodeModulePaths,
  },
};
